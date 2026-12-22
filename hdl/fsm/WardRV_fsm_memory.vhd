-------------------------------------------------------------------------------
-- Title      : WardRV Memory Unit
-- Project    : WardRV
-------------------------------------------------------------------------------
-- Description: 
-- This module handles the Data Memory (MEM) stage.
-- It manages the alignment of memory accesses (Byte, Half-word, Word) for both
-- read and write operations, and handles sign extension for load instructions.
-- BYTE_ACCESS (core with an 8-bit ALU) : each access is a sequence of byte
-- requests (one byte enable, the byte on every lane), no alignment shifter :
-- an SBI bus of 8 bits needs no bridge.
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-04-06  1.0      mrosiere Created
-- 2026-12-18  1.1      mrosiere Generic BYTE_ACCESS : one byte per request
-- 2026-12-20  1.2      mrosiere dmem_rdata_o not registered (word access) : the
--                               FSM writes it in alu_res_r
-- 2026-12-21  1.3      mrosiere dmem_kill_i : the registered request does not
--                               go on the bus (exception found with it)
-- 2026-12-22  1.4      mrosiere Word access : the write data is replicated on
--                               the byte lanes by the size (a byte on the four
--                               lanes, a half-word on both halves), not shifted
--                               by the address
-- 2026-12-22  1.5      mrosiere Word access : the load data is the byte or the
--                               half-word of the address (selected by its bits
--                               1..0), not the word shifted
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_pkg.all;

entity WardRV_fsm_memory is
  generic (
    BYTE_ACCESS         : boolean := false   -- One byte per request (sequence of bytes)
  );
  port (
    clk_i               : in  std_logic;
    arst_b_i            : in  std_logic;

    -- Control signals from FSM/Decoder
    dmem_valid_i        : in  std_logic;
    dmem_kill_i         : in  std_logic;  -- The request registered in the last cycle stays off the bus (exception of the instruction)
    addr_i              : in  std_logic_vector(31 downto 0);
    wdata_i             : in  std_logic_vector(31 downto 0);
    we_i                : in  std_logic;
    be_i                : in  std_logic_vector(3 downto 0);  -- Size : "0001" byte, "0011" half-word, "1111" word
    data_unsigned_i     : in  std_logic;

    -- Status/Data back to FSM and Register File
    dmem_ready_o        : out std_logic;
    dmem_rdata_o        : out std_logic_vector(31 downto 0); -- Load data, with the last dmem_ready_o (written in alu_res_r by the FSM)

    -- Physical Data Memory Interface (SBI Bus)
    dmem_ini_o           : out dmem_ini_t;
    dmem_tgt_i           : in  dmem_tgt_t
  );
end entity WardRV_fsm_memory;

architecture behavioural of WardRV_fsm_memory is

  -- Load data : sign / zero extension of a byte or a half-word
  function extend(d : std_logic_vector(31 downto 0); be : std_logic_vector(3 downto 0); is_unsigned : std_logic) return std_logic_vector is
  begin
    case be is
      when "0001"  => -- Byte access
        if is_unsigned = '1' then
          return std_logic_vector(resize(unsigned(d(7 downto 0)), 32));
        end if;
        return std_logic_vector(resize(signed(d(7 downto 0)), 32));
      when "0011"  => -- Half-word access
        if is_unsigned = '1' then
          return std_logic_vector(resize(unsigned(d(15 downto 0)), 32));
        end if;
        return std_logic_vector(resize(signed(d(15 downto 0)), 32));
      when others  => -- Word access
        return d;
    end case;
  end function;

  signal dmem_valid_r       : std_logic;
begin

  gen_word : if not BYTE_ACCESS
  generate
    signal dmem_be_aligned    : std_logic_vector(3 downto 0);
    signal dmem_wdata_aligned : std_logic_vector(31 downto 0);
    signal rdata_byte         : std_logic_vector(7 downto 0);  -- Byte of the address (lane 0 to 3)
    signal rdata_byte_hi      : std_logic_vector(7 downto 0);  -- Upper byte of the half-word of the address (lane 1 or 3)
  begin
    -- Memory request valid signal (introduces a one-cycle delay for the bus handshake)
    process(clk_i, arst_b_i)
    begin
      if arst_b_i = '0' then
        dmem_valid_r <= '0';
      elsif rising_edge(clk_i) then
        dmem_valid_r <= dmem_valid_i;
      end if;
    end process;

    -- Alignment logic: the byte enables are shifted to the byte lanes of the
    -- address. The write data is not : a byte is put on the four lanes, a
    -- half-word on both halves (the byte enables select the lanes written),
    -- so the data does not depend on the address.
    dmem_be_aligned     <= std_logic_vector(shift_left(unsigned(be_i   ), to_integer(unsigned(addr_i(1 downto 0)))));
    dmem_wdata_aligned  <= wdata_i( 7 downto 0) & wdata_i(7 downto 0) & wdata_i( 7 downto 0) & wdata_i(7 downto 0) when be_i(1) = '0' else  -- Byte
                           wdata_i(15 downto 0)                       & wdata_i(15 downto 0)                       when be_i(3) = '0' else  -- Half-word
                           wdata_i;                                                                                                         -- Word

    -- SBI Output Assignment
    dmem_ini_o.valid <= dmem_valid_r and not dmem_kill_i;
    dmem_ini_o.addr  <= addr_i            ;
    dmem_ini_o.wdata <= dmem_wdata_aligned;
    dmem_ini_o.we    <= we_i              ;
    dmem_ini_o.be    <= dmem_be_aligned   ;

    dmem_ready_o    <= dmem_tgt_i.ready;

    -- Load Data Formatting : extract the correct portion of the 32b word
    -- (the byte of the address, the half-word of its half, or the word : an
    -- aligned access) and apply sign/zero extension. Not registered : the
    -- FSM writes it in alu_res_r with the ready (the address is no longer
    -- needed)
    rdata_byte    <= dmem_tgt_i.rdata(8*to_integer(unsigned(addr_i(1 downto 0)))+7 downto 8*to_integer(unsigned(addr_i(1 downto 0))));
    rdata_byte_hi <= dmem_tgt_i.rdata(31 downto 24) when addr_i(1) = '1' else dmem_tgt_i.rdata(15 downto 8);
    dmem_rdata_o  <= extend(dmem_tgt_i.rdata(31 downto 16) & rdata_byte_hi & rdata_byte,
                            be_i, data_unsigned_i);
  end generate gen_word;

  --------------------------------------------------------------------
  -- Byte access : the bytes of the access one after the other, at
  -- addr_i + byte_r (aligned access : no carry out of bits 1..0). Each
  -- request is held until ready, then a cycle without request. The byte
  -- is written on every lane, the byte enable is the lane of the address,
  -- the byte read is taken from this lane.
  --------------------------------------------------------------------
  gen_byte : if BYTE_ACCESS
  generate
    signal byte_r  : unsigned(1 downto 0);           -- Byte of the access (0 to size - 1)
    signal last    : std_logic;                      -- Last byte of the access
    signal addr_lo : std_logic_vector(1 downto 0);   -- Address of the byte, bits 1..0
    signal lane    : natural range 0 to 3;
    signal wbyte   : std_logic_vector(7 downto 0);   -- Byte byte_r of wdata_i
    signal data_r  : std_logic_vector(23 downto 0);  -- Bytes read before the last one, byte k in byte k
    signal rbyte   : std_logic_vector(7 downto 0);   -- Byte arriving (lane of the address)
    signal data    : std_logic_vector(31 downto 0);  -- data_r and the byte arriving
  begin
    last    <= '1' when byte_r = 3 else not be_i(to_integer(byte_r) + 1);
    addr_lo <= addr_i(1 downto 0) or std_logic_vector(byte_r);
    lane    <= to_integer(unsigned(addr_lo));
    wbyte   <= wdata_i(8*to_integer(byte_r)+7 downto 8*to_integer(byte_r));
    rbyte   <= dmem_tgt_i.rdata(8*lane+7 downto 8*lane);

    process(clk_i, arst_b_i)
    begin
      if arst_b_i = '0' then
        dmem_valid_r <= '0';
        byte_r       <= (others => '0');
        data_r       <= (others => '0');
      elsif rising_edge(clk_i) then
        dmem_valid_r <= dmem_valid_i and not (dmem_valid_r and dmem_tgt_i.ready);
        if dmem_valid_r = '1' and dmem_tgt_i.ready = '1' and byte_r /= 3 then
          data_r(8*to_integer(byte_r)+7 downto 8*to_integer(byte_r)) <= rbyte;
        end if;
        -- Next byte ; 0 after the access (the FSM leaves S_MEMORY with the
        -- ready of the last byte)
        if dmem_valid_i = '0' then
          byte_r <= (others => '0');
        elsif dmem_valid_r = '1' and dmem_tgt_i.ready = '1' then
          byte_r <= byte_r + 1;
        end if;
      end if;
    end process;

    dmem_ini_o.valid <= dmem_valid_r and not dmem_kill_i;
    dmem_ini_o.addr  <= addr_i(31 downto 2) & addr_lo;
    dmem_ini_o.wdata <= wbyte & wbyte & wbyte & wbyte;
    dmem_ini_o.we    <= we_i;
    process(all)
    begin
      dmem_ini_o.be       <= (others => '0');
      dmem_ini_o.be(lane) <= '1';
    end process;

    dmem_ready_o   <= dmem_valid_r and not dmem_kill_i and dmem_tgt_i.ready and last;
    -- Load data, used with the ready of the last byte : the bytes before it
    -- (data_r) and the byte arriving, which is byte 0 (LB), 1 (LH) or 3 (LW)
    data(31 downto 24) <= rbyte;
    data(23 downto 16) <= data_r(23 downto 16);
    data(15 downto  8) <= rbyte when byte_r = 1 else data_r(15 downto 8);
    data( 7 downto  0) <= rbyte when byte_r = 0 else data_r( 7 downto 0);

    dmem_rdata_o   <= extend(data, be_i, data_unsigned_i);
  end generate gen_byte;

end architecture behavioural;
