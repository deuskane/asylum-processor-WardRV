-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : sbi_WardRV_fsm.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: 
-- This module implements a wrapper for the WardRV_fsm processor, 
-- providing an interface compatible with sbi_OpenBlaze8.
-- It includes the dmem2sbi bridge to translate the 32-bit data interface 
-- into a sequence of 8-bit SBI transactions.
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-11-17  1.1      mrosiere Debug generics and ports (to WardRV_fsm)
-- 2026-11-18  1.2      mrosiere TRIGGER_RANGE_ENABLE
-- 2026-12-17  1.3      mrosiere Generics RV32E, ZICSR
-- 2026-12-18  1.4      mrosiere Generics SHIFT_STEP, ALU_WIDTH ; ALU_WIDTH = 8 :
--                               byte requests on the SBI bus, no dmem2sbi
-- 2026-12-19  1.5      mrosiere timer_interrupt_i (machine timer interrupt,
--                               '0' by default : same ports as the other CPU)
-- 2026-12-20  1.6      mrosiere Generic ZMMUL
-- 2026-12-20  1.7      mrosiere Generic M
-- 2026-12-20  1.8      mrosiere ics_o : no request in the cycle the instruction
--                               is accepted (one read per instruction)
-- 2026-12-21  1.9      mrosiere Generic C (two reads for a 32-bit instruction
--                               across two words, none from the buffer)
-- 2026-12-21  1.10     mrosiere Generic RF_READ_PORTS
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.sbi_pkg.all;
use     asylum.WardRV_debug_pkg.all;

entity sbi_WardRV_fsm is
  generic (
     -- WardRV specific generics
     HARTID            : std_logic_vector(31 downto 0) := (others => '0');
     RESET_ADDR        : std_logic_vector(31 downto 0) := (others => '0');
     RV32E             : boolean := false; -- RV32E base (16 registers) instead of RV32I
     ZICSR             : boolean := true;  -- Zicsr : CSRs, interrupt (needed by the debug options)
     ZMMUL             : boolean := false; -- Zmmul : MUL, MULH, MULHSU, MULHU (multi-cycle)
     M                 : boolean := false; -- M : Zmmul and DIV, DIVU, REM, REMU (multi-cycle)
     C                 : boolean := false; -- C (Zca) : compressed instructions (16 bits)
     ALU_WIDTH         : positive := 32;   -- Bits computed by the ALU per cycle (8 or 32)
     SHIFT_STEP        : positive := 32;   -- Bits shifted per cycle (1, 2, 4, 8, 16 or 32 : one cycle), limited to ALU_WIDTH
     RF_READ_PORTS     : positive := 2;    -- Register file read ports : 2, or 1 (rs2 read in a cycle of its own)
     IADDR_WIDTH       : natural := 32;
     IADDR_ALIGN_BITS  : natural := 0;  -- byte address : IADDR_WIDTH + IADDR_ALIGN_BITS <= 32

     -- Debug (see WardRV_fsm)
     DEBUG_ENABLE         : boolean := false;
     NB_TRIGGERS          : natural := 0;
     EBREAK_EXCEPTION     : boolean := false;
     RESETHALTREQ_ENABLE  : boolean := false;
     TRIGGER_RANGE_ENABLE : boolean := false
  );
  port (
    clk_i            : in    std_logic;
    cke_i            : in    std_logic;
    arstn_i          : in    std_logic; -- asynchronous reset (active low)

    -- Instructions
    ics_o            : out std_logic;
    iaddr_o          : out std_logic_vector(IADDR_WIDTH-1 downto 0);
    idata_i          : in  std_logic_vector(32-1 downto 0);
    
    -- Bus (SBI)
    sbi_ini_o        : out   sbi_ini_t;
    sbi_tgt_i        : in    sbi_tgt_t;

    -- Interruption
    interrupt_i      : in    std_logic;
    interrupt_ack_o  : out   std_logic;
    timer_interrupt_i: in    std_logic := '0';   -- Machine timer interrupt (mtime >= mtimecmp)

    -- Debug (DEBUG_ENABLE) : to / from WardRV_dbg_dm
    dbg_hart_req_i   : in    dbg_hart_req_t := DBG_HART_REQ_NULL;
    dbg_mem_ini_o    : out   dmem_ini_t;
    dbg_mem_tgt_i    : in    dmem_tgt_t     := DMEM_TGT_NULL
  );
end entity sbi_WardRV_fsm;

architecture rtl of sbi_WardRV_fsm is
  signal imem_ini : imem_ini_t;
  signal imem_tgt : imem_tgt_t;
  signal dmem_ini : dmem_ini_t;
  signal dmem_tgt : dmem_tgt_t;
  
  signal ics      : std_logic;
  signal ics_r    : std_logic;
begin

  -- Instruction mapping : the core requests the instruction in the cycle
  -- before S_FETCH_DECODE and during it ; the memory answers one cycle after
  -- ics_o. No new request in the cycle the answer is accepted (ics_r and
  -- cke_i) : one read per instruction
  ics            <= imem_ini.valid and not (ics_r and cke_i);
  ics_o          <= ics;
  iaddr_o        <= imem_ini.addr(IADDR_WIDTH-1+IADDR_ALIGN_BITS downto IADDR_ALIGN_BITS);

  process(clk_i, arstn_i)
  begin
    if arstn_i = '0' then
      ics_r <= '0';
    elsif rising_edge(clk_i) then
      ics_r <= ics;
    end if;
  end process;

  imem_tgt.inst  <= idata_i;
  imem_tgt.ready <= cke_i and ics_r;
  
  interrupt_ack_o <= '0';

  ins_WardRV_fsm : entity asylum.WardRV_fsm
    generic map (
      HARTID               => HARTID,
      RESET_ADDR           => RESET_ADDR,
      RV32E                => RV32E,
      ZICSR                => ZICSR,
      ZMMUL                => ZMMUL,
      M                    => M,
      C                    => C,
      ALU_WIDTH            => ALU_WIDTH,
      SHIFT_STEP           => SHIFT_STEP,
      RF_READ_PORTS        => RF_READ_PORTS,
      DEBUG_ENABLE         => DEBUG_ENABLE,
      NB_TRIGGERS          => NB_TRIGGERS,
      EBREAK_EXCEPTION     => EBREAK_EXCEPTION,
      RESETHALTREQ_ENABLE  => RESETHALTREQ_ENABLE,
      TRIGGER_RANGE_ENABLE => TRIGGER_RANGE_ENABLE
    )
    port map (
      clk_i      => clk_i,
      arst_b_i   => arstn_i,
      imem_ini_o => imem_ini,
      imem_tgt_i => imem_tgt,
      dmem_ini_o => dmem_ini,
      dmem_tgt_i => dmem_tgt,
      meip_i     => interrupt_i,
      mtip_i     => timer_interrupt_i,
      dbg_hart_req_i => dbg_hart_req_i,
      dbg_mem_ini_o  => dbg_mem_ini_o,
      dbg_mem_tgt_i  => dbg_mem_tgt_i
    );

  -- 32-bit requests : dmem2sbi makes one SBI access per byte
  gen_dmem2sbi : if ALU_WIDTH /= 8
  generate
    ins_dmem2sbi : entity asylum.dmem2sbi
      port map (
        clk_i      => clk_i,
        arst_b_i   => arstn_i,
        dmem_ini_i => dmem_ini,
        dmem_tgt_o => dmem_tgt,
        sbi_ini_o  => sbi_ini_o,
        sbi_tgt_i  => sbi_tgt_i
      );
  end generate gen_dmem2sbi;

  -- 8-bit ALU : the core makes one request per byte (the byte on every lane),
  -- one SBI access each : wires only
  gen_byte : if ALU_WIDTH = 8
  generate
    sbi_ini_o.cs     <= dmem_ini.valid;
    sbi_ini_o.we     <=     dmem_ini.we;
    sbi_ini_o.re     <= not dmem_ini.we;
    sbi_ini_o.addr   <= std_logic_vector(resize(unsigned(dmem_ini.addr), sbi_ini_o.addr'length));
    sbi_ini_o.wdata  <= dmem_ini.wdata(7 downto 0);
    dmem_tgt.ready   <= sbi_tgt_i.ready;
    dmem_tgt.rdata   <= sbi_tgt_i.rdata & sbi_tgt_i.rdata & sbi_tgt_i.rdata & sbi_tgt_i.rdata;
    dmem_tgt.err     <= '0';
  end generate gen_byte;

end architecture rtl;