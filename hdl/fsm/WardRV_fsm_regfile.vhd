-------------------------------------------------------------------------------
-- Title      : WardRV Register file
-- Project    : WardRV
-------------------------------------------------------------------------------
-- Description: 
-- This module handles the register file : one read port (the FSM reads rs1
-- in S_FETCH_DECODE, rs2 after it), one write port
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-04-06  1.0      mrosiere Created
-- 2026-12-17  1.1      mrosiere RV32E (16 registers), SIM_RANDOM_INIT => true
--                               (simulation only)
-- 2026-12-18  1.2      mrosiere One read port (ram_1r1w)
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;
library asylum;
use     asylum.logic_pkg.all;
use     asylum.ram_pkg.all;

entity WardRV_fsm_regfile is
  generic (
    RV32E       : boolean := false -- 16 registers (x0 to x15) instead of 32
  );
  port (
    clk_i       : in  std_logic;
    arst_b_i    : in  std_logic;
    -- Read Port (x0 and a disabled read give 0)
    rs_re_i     : in  std_logic;
    rs_addr_i   : in  std_logic_vector(4 downto 0);
    rs_rdata_o  : out std_logic_vector(31 downto 0);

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

  signal rs_re     : std_logic;
  signal rs_rdata  : std_logic_vector(31 downto 0);
begin

  rs_re <= '1' when (rs_re_i = '1') and (rs_addr_i /= "00000") else '0';

  regfile_ram : ram_1r1w
    generic map (
      WIDTH     => 32,
      DEPTH     => 2**ADDR_WIDTH,
      SYNC_READ => false,
      -- Simulation only : the registers have a random content at power-on (the
      -- program writes a register before it uses it ; a debugger reads them all)
      SIM_RANDOM_INIT => true
    )
    port map (
      clk_i    => clk_i,
      cke_i    => '1',
      re_i     => rs_re,
      raddr_i  => rs_addr_i(ADDR_WIDTH-1 downto 0),
      rdata_o  => rs_rdata,
      we_i     => rd_we_i,
      waddr_i  => rd_addr_i(ADDR_WIDTH-1 downto 0),
      wdata_i  => rd_wdata_i
    );

  rs_rdata_o <= rs_rdata when (rs_re = '1') else (others => '0');

  -- synthesis translate_off
  -- A program compiled for RV32I on an RV32E core
  process(clk_i)
  begin
    if rising_edge(clk_i) and RV32E
    then
      assert not ((rd_we_i = '1' and rd_addr_i(4) = '1') or
                  (rs_re_i = '1' and rs_addr_i(4) = '1'))
        report "WardRV_fsm_regfile : RV32E, the instruction uses a register of x16 to x31"
        severity error;
    end if;
  end process;
  -- synthesis translate_on

end architecture behavioural;
