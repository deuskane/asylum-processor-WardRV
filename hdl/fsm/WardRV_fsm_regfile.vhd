-------------------------------------------------------------------------------
-- Title      : WardRV Register file
-- Project    : WardRV
-------------------------------------------------------------------------------
-- Description:
-- This module handles the register file : one write port, one or two read
-- ports (READ_PORTS). With two ports the FSM reads rs1 and rs2 when the
-- instruction arrives (S_FETCH_DECODE) ; with one port, rs1 then rs2 (S_RS2)
-- on port 1. ram_2r1w keeps one storage : a second read multiplexer, no
-- second copy of the registers.
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-04-06  1.0      mrosiere Created
-- 2026-12-17  1.1      mrosiere RV32E (16 registers), SIM_RANDOM_INIT => true
--                               (simulation only)
-- 2026-12-18  1.2      mrosiere One read port (ram_1r1w)
-- 2026-12-21  1.3      mrosiere Generic READ_PORTS : one or two read ports
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;
library asylum;
use     asylum.logic_pkg.all;
use     asylum.ram_pkg.all;

entity WardRV_fsm_regfile is
  generic (
    RV32E       : boolean  := false; -- 16 registers (x0 to x15) instead of 32
    READ_PORTS  : positive := 2      -- Read ports : 1 or 2 (port 2 unused with 1)
  );
  port (
    clk_i       : in  std_logic;
    arst_b_i    : in  std_logic;
    -- Read Ports (x0 and a disabled read give 0)
    rs1_re_i    : in  std_logic;
    rs1_addr_i  : in  std_logic_vector(4 downto 0);
    rs1_rdata_o : out std_logic_vector(31 downto 0);
    rs2_re_i    : in  std_logic := '0';
    rs2_addr_i  : in  std_logic_vector(4 downto 0) := (others => '0');
    rs2_rdata_o : out std_logic_vector(31 downto 0);

    -- Write Port
    rd_addr_i   : in  std_logic_vector(4 downto 0);
    rd_wdata_i  : in  std_logic_vector(31 downto 0);
    rd_we_i     : in  std_logic
  );
end entity WardRV_fsm_regfile;

architecture behavioural of WardRV_fsm_regfile is
  -- Bits of a register address used by the register file : RV32E ignores
  -- bit 4 (the instructions that name x16 to x31 are reserved)
  constant ADDR_WIDTH : positive := mux2(RV32E, 4, 5);

  signal rs1_re    : std_logic;
  signal rs1_rdata : std_logic_vector(31 downto 0);
  signal rs2_re    : std_logic;
  signal rs2_rdata : std_logic_vector(31 downto 0);
begin

  assert READ_PORTS = 1 or READ_PORTS = 2
    report "WardRV_fsm_regfile : READ_PORTS must be 1 or 2"
    severity failure;

  rs1_re <= '1' when (rs1_re_i = '1') and (rs1_addr_i /= "00000") else '0';
  rs2_re <= '1' when (rs2_re_i = '1') and (rs2_addr_i /= "00000") else '0';

  -- Simulation only : the registers have a random content at power-on (the
  -- program writes a register before it uses it ; a debugger reads them all)
  gen_1r : if READ_PORTS = 1
  generate
    regfile_ram : ram_1r1w
      generic map (
        WIDTH           => 32,
        DEPTH           => 2**ADDR_WIDTH,
        SYNC_READ       => false,
        SIM_RANDOM_INIT => true
      )
      port map (
        clk_i    => clk_i,
        cke_i    => '1',
        re_i     => rs1_re,
        raddr_i  => rs1_addr_i(ADDR_WIDTH-1 downto 0),
        rdata_o  => rs1_rdata,
        we_i     => rd_we_i,
        waddr_i  => rd_addr_i(ADDR_WIDTH-1 downto 0),
        wdata_i  => rd_wdata_i
      );
    rs2_rdata <= (others => '0');
  end generate gen_1r;

  gen_2r : if READ_PORTS = 2
  generate
    regfile_ram : ram_2r1w
      generic map (
        WIDTH           => 32,
        DEPTH           => 2**ADDR_WIDTH,
        SYNC_READ       => false,
        SIM_RANDOM_INIT => true
      )
      port map (
        clk_i    => clk_i,
        cke_i    => '1',
        re0_i    => rs1_re,
        raddr0_i => rs1_addr_i(ADDR_WIDTH-1 downto 0),
        rdata0_o => rs1_rdata,
        re1_i    => rs2_re,
        raddr1_i => rs2_addr_i(ADDR_WIDTH-1 downto 0),
        rdata1_o => rs2_rdata,
        we_i     => rd_we_i,
        waddr_i  => rd_addr_i(ADDR_WIDTH-1 downto 0),
        wdata_i  => rd_wdata_i
      );
  end generate gen_2r;

  rs1_rdata_o <= rs1_rdata when (rs1_re = '1') else (others => '0');
  rs2_rdata_o <= rs2_rdata when (rs2_re = '1') else (others => '0');

  -- synthesis translate_off
  -- A program compiled for RV32I on an RV32E core
  process(clk_i)
  begin
    if rising_edge(clk_i) and RV32E
    then
      assert not ((rd_we_i  = '1' and rd_addr_i(4)  = '1') or
                  (rs1_re_i = '1' and rs1_addr_i(4) = '1') or
                  (rs2_re_i = '1' and rs2_addr_i(4) = '1'))
        report "WardRV_fsm_regfile : RV32E, the instruction uses a register of x16 to x31"
        severity error;
    end if;
  end process;
  -- synthesis translate_on

end architecture behavioural;
