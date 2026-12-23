-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    :
-------------------------------------------------------------------------------
-- File       : WardRV_dbg_dm_mem.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description:
-- Debug memory of the Debug Module (execution-based debug, Debug Spec 1.0
-- chapter 3.7.1 and appendix A.2) : what the hart executes and accesses in
-- debug mode at 0xFFFF_F800 (map in WardRV_debug_pkg). Synchronous : two
-- wait states, the address and the read data are registered and an access
-- takes place in the cycle of ready (the core reads rs1 from the instruction that arrives : a
-- combinational memory would close a loop through the ALU and the pc).
--  * debug ROM (WardRV_dbg_rom_pkg, from esw/debug_rom/debug_rom.S)
--  * GO / RESUME flags read by the ROM, HALTED / RESUMING strobes written
--    by the ROM
--  * abstract command program, built from the command register (Access
--    Register only), followed by the program buffer and an ebreak
--  * data registers (read and written by the abstract command program)
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-11-17  1.0      mrosiere Created
-- 2026-12-18  1.1      mrosiere Byte writes (be) : data_be_o for the data
--                               registers, strobes on byte 0 only
-- 2026-12-19  1.2      mrosiere Synchronous : one wait state, read data
-- 2026-12-20  1.3      mrosiere exception_o : write of EXCEPTION (exception
--                               entry of the ROM)
-- 2026-12-22  1.4      mrosiere Maximum frequency : address registered (addr_r),
--                               two wait states (was one) : the address of the
--                               hart does not cross the read multiplexer in the
--                               cycle of the request ; write strobes from the
--                               write flag alone (a valid data request)
--                               registered
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.RV_pkg.all;
use     asylum.WardRV_pkg.all;
use     asylum.WardRV_debug_pkg.all;
use     asylum.WardRV_dbg_rom_pkg.all;

entity WardRV_dbg_dm_mem is
  generic (
    PROGBUF_SIZE   : natural  := 2                                -- Program buffer (words)
   ;DATA_COUNT     : positive := 2                                -- Data registers
  );
  port (
    clk_i          : in  std_logic
   ;arst_b_i       : in  std_logic
    -- Hart (debug mode)
   ;dbg_mem_ini_i  : in  dmem_ini_t
   ;dbg_mem_tgt_o  : out dmem_tgt_t
    -- From the Debug Module
   ;cmd_i          : in  std_logic_vector(32-1 downto 0)          -- command register
   ;progbuf_i      : in  dbg_words_t                              -- At least PROGBUF_SIZE words
   ;data_i         : in  dbg_words_t(0 to DATA_COUNT-1)
   ;go_i           : in  std_logic
   ;resume_i       : in  std_logic
    -- Writes of the hart (one cycle)
   ;halted_o       : out std_logic
   ;resuming_o     : out std_logic
   ;exception_o    : out std_logic                                -- An exception ended the command
   ;data_we_o      : out std_logic
   ;data_idx_o     : out natural range 0 to DATA_COUNT-1
   ;data_wdata_o   : out std_logic_vector(32-1 downto 0)
   ;data_be_o      : out std_logic_vector(4-1 downto 0)            -- Bytes written
  );
end entity WardRV_dbg_dm_mem;

architecture rtl of WardRV_dbg_dm_mem is

  -- Word index of each region
  constant WI_HALTED   : natural := DBG_HALTED   / 4;
  constant WI_RESUMING : natural := DBG_RESUMING / 4;
  constant WI_GO       : natural := DBG_GO       / 4;
  constant WI_RESUME   : natural := DBG_RESUME   / 4;
  constant WI_EXCEPTION: natural := DBG_EXCEPTION/ 4;
  constant WI_ABSTRACT : natural := DBG_ABSTRACT / 4;
  constant WI_PROGBUF  : natural := DBG_PROGBUF  / 4;
  constant WI_DATA     : natural := DBG_DATA     / 4;

  -- x0-relative address of data0
  constant DATA0       : integer := DBG_DATA - 16#800#;
  constant S0          : natural := 8;

  constant NOP         : std_logic_vector(32-1 downto 0) := rv_i_type(0, 0, F3_ADD , 0, OPC_OP_IMM);
  constant EBREAK      : std_logic_vector(32-1 downto 0) := rv_i_type(1, 0, F3_PRIV, 0, OPC_SYSTEM);

  -----------------------------------------------------------------------------
  -- Abstract command program of an Access Register command (5 words) :
  --   GPR read  : sw   xN, data0(zero)
  --   GPR write : lw   xN, data0(zero)
  --   CSR read  : csrw dscratch0, s0 ; csrr s0, csr ; sw s0, data0(zero)
  --               csrr s0, dscratch0
  --   CSR write : csrw dscratch0, s0 ; lw s0, data0(zero) ; csrw csr, s0
  --               csrr s0, dscratch0
  -- then ebreak, or a nop that falls into the program buffer (postexec).
  -- The Debug Module only starts supported commands : regno is a GPR
  -- (0x1000-0x101F, bit 12 set) or a CSR (0x0000-0x0FFF).
  -----------------------------------------------------------------------------
  function abstract_program(cmd : std_logic_vector(32-1 downto 0)) return dbg_words_t is
    alias    postexec  : std_logic is cmd(18);
    alias    transfer  : std_logic is cmd(17);
    alias    cmd_write : std_logic is cmd(16);
    alias    is_gpr    : std_logic is cmd(12);
    constant GPR       : natural := to_integer(unsigned(cmd(4 downto 0)));
    constant CSR       : natural := to_integer(unsigned(cmd(11 downto 0)));
    constant DSCRATCH0 : natural := to_integer(unsigned(CSR_DSCRATCH0));
    variable p         : dbg_words_t(0 to DBG_ABSTRACT_SIZE-1) := (others => NOP);
  begin
    if transfer = '1' and is_gpr = '1'
    then
      if cmd_write = '0'
      then
        p(0) := rv_s_type(DATA0, GPR, 0, F3_SW, OPC_STORE);
      else
        p(0) := rv_i_type(DATA0, 0, F3_LW, GPR, OPC_LOAD);
      end if;
    elsif transfer = '1'
    then
      p(0) := rv_i_type(DSCRATCH0, S0, F3_CSRRW, 0, OPC_SYSTEM);
      if cmd_write = '0'
      then
        p(1) := rv_i_type(CSR, 0, F3_CSRRS, S0, OPC_SYSTEM);
        p(2) := rv_s_type(DATA0, S0, 0, F3_SW, OPC_STORE);
      else
        p(1) := rv_i_type(DATA0, 0, F3_LW, S0, OPC_LOAD);
        p(2) := rv_i_type(CSR, S0, F3_CSRRW, 0, OPC_SYSTEM);
      end if;
      p(3) := rv_i_type(DSCRATCH0, 0, F3_CSRRS, S0, OPC_SYSTEM);
    end if;
    if postexec = '0'
    then
      p(4) := EBREAK;
    end if;
    return p;
  end function abstract_program;

  signal   wi          : natural range 0 to 2**(DBG_MEM_AWIDTH-2)-1;
  signal   write       : std_logic;
  signal   abstract    : dbg_words_t(0 to DBG_ABSTRACT_SIZE-1);
  signal   rdata       : std_logic_vector(32-1 downto 0);
  signal   rdata_r     : std_logic_vector(32-1 downto 0);
  signal   addr_r      : std_logic_vector(DBG_MEM_AWIDTH-1 downto 2);  -- Word of the access
  signal   wait_r      : std_logic;                                    -- Second cycle of the access : addr_r is read
  signal   ready_r     : std_logic;

begin  -- architecture rtl

  assert DBG_ROM_CONTENT'length <= WI_HALTED
    report "WardRV_dbg_dm_mem : the debug ROM overlaps HALTED" severity failure;

  wi       <= to_integer(unsigned(addr_r));
  write    <= dbg_mem_ini_i.we and ready_r;  -- In the cycle of ready (we : a valid data request, not the instruction request)
  abstract <= abstract_program(cmd_i);

  -----------------------------------------------------------------------------
  -- Read
  -----------------------------------------------------------------------------
  process(all)
  begin
    rdata <= (others => '0');
    if    wi < DBG_ROM_CONTENT'length
    then
      rdata    <= DBG_ROM_CONTENT(wi);
    elsif wi = WI_GO
    then
      rdata(0) <= go_i;
    elsif wi = WI_RESUME
    then
      rdata(0) <= resume_i;
    elsif wi >= WI_ABSTRACT and wi < WI_ABSTRACT + DBG_ABSTRACT_SIZE
    then
      rdata    <= abstract(wi - WI_ABSTRACT);
    elsif wi >= WI_PROGBUF  and wi < WI_PROGBUF  + PROGBUF_SIZE
    then
      rdata    <= progbuf_i(wi - WI_PROGBUF);
    elsif wi  = WI_PROGBUF  + PROGBUF_SIZE
    then
      -- Implicit ebreak after the program buffer
      rdata    <= EBREAK;
    elsif wi >= WI_DATA     and wi < WI_DATA     + DATA_COUNT
    then
      rdata    <= data_i(wi - WI_DATA);
    end if;
  end process;

  -- Two wait states (the request is held until ready) : the address is
  -- registered in the cycle of the request (addr_r), the data read at this
  -- address in the next one (rdata_r), ready in the third one, with the
  -- writes. The address of the hart (its next pc, or the result of its ALU)
  -- and the read multiplexer are in two different cycles. Only in debug
  -- mode : the hart reads this memory nowhere else.
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0'
    then
      addr_r  <= (others => '0');
      wait_r  <= '0';
      ready_r <= '0';
      rdata_r <= (others => '0');
    elsif rising_edge(clk_i)
    then
      if dbg_mem_ini_i.valid = '1' and wait_r = '0' and ready_r = '0'
      then
        addr_r <= dbg_mem_ini_i.addr(DBG_MEM_AWIDTH-1 downto 2);
      end if;
      wait_r  <= dbg_mem_ini_i.valid and not wait_r and not ready_r;
      ready_r <= wait_r;
      rdata_r <= rdata;
    end if;
  end process;

  dbg_mem_tgt_o.ready <= ready_r;
  dbg_mem_tgt_o.rdata <= rdata_r;
  dbg_mem_tgt_o.err   <= '0';

  -----------------------------------------------------------------------------
  -- Writes, of a word or of some bytes (be) : a core with a narrow ALU
  -- writes a word byte by byte. HALTED, RESUMING and EXCEPTION : one strobe per word,
  -- on byte 0. Data registers : only the enabled bytes are written.
  -----------------------------------------------------------------------------
  halted_o     <= write and dbg_mem_ini_i.be(0) when wi = WI_HALTED   else '0';
  resuming_o   <= write and dbg_mem_ini_i.be(0) when wi = WI_RESUMING else '0';
  exception_o  <= write and dbg_mem_ini_i.be(0) when wi = WI_EXCEPTION else '0';
  data_we_o    <= write when wi >= WI_DATA and wi < WI_DATA + DATA_COUNT else '0';
  data_idx_o   <= wi - WI_DATA when wi >= WI_DATA and wi < WI_DATA + DATA_COUNT else 0;
  data_wdata_o <= dbg_mem_ini_i.wdata;
  data_be_o    <= dbg_mem_ini_i.be;

end architecture rtl;
