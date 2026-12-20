-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    :
-------------------------------------------------------------------------------
-- File       : WardRV_fsm_muldiv.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Multi-cycle multiplier of WardRV_fsm (Zmmul : MUL, MULH,
-- MULHSU, MULHU), one bit of rs1 per cycle with one 33-bit adder.
--
-- The 64-bit product is {acc_r, lo} : lo is alu_res_r of WardRV_fsm (rs1 at
-- the start, read on lo_i, written with lo_o in every cycle), acc_r is the
-- high word. rs2 stays on the read port of the register file in S_EXECUTE
-- (rs2_i) : no copy. An operation takes 34 cycles (run_i = '1') :
--   cycle 0      : setup, acc_r <= 0
--   cycles 1..32 : one step per bit of rs1, the low bit first (shift and add)
--                    acc_r + (lo(0) ? rs2 : 0), then {acc_r, lo} >> 1
--                  In the last step, rs1(31) has a weight of -2^31 when rs1
--                  is signed (MULH, MULHSU) : rs2 is subtracted. With a signed
--                  rs2 (MULH), acc_r and rs2 are sign extended to 33 bits.
--   cycle 33     : result, lo_o <= lo (MUL) or acc_r (MULH, MULHSU, MULHU),
--                  done_o = '1'
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-12-20  1.0      mrosiere Created : Zmmul, multi-cycle
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.RV_pkg.all;

entity WardRV_fsm_muldiv is
  port (
    clk_i    : in  std_logic;                      -- Clock
    arst_b_i : in  std_logic;                      -- Asynchronous reset, active low

    run_i    : in  std_logic;                      -- S_EXECUTE of a multiplication (cycle counter back to 0 after done_o)
    op_i     : in  std_logic_vector(2 downto 0);   -- funct3 : F3_MUL, F3_MULH, F3_MULHSU, F3_MULHU
    lo_i     : in  std_logic_vector(31 downto 0);  -- alu_res_r : rs1 in cycle 0, then the low word
    rs2_i    : in  std_logic_vector(31 downto 0);  -- rs2, the same during the operation
    lo_o     : out std_logic_vector(31 downto 0);  -- Next value of alu_res_r : the result in the last cycle
    done_o   : out std_logic                       -- Last cycle of the operation
  );
end entity WardRV_fsm_muldiv;

architecture behavioural of WardRV_fsm_muldiv is
  constant LAST       : natural := 33;

  signal op           : bit_vector(2 downto 0);
  signal cnt_r        : natural range 0 to LAST;  -- Cycle of the operation
  signal setup        : std_logic;                -- Cycle 0
  signal step         : std_logic;                -- Cycles 1 to 32
  signal last_step    : std_logic;                -- Cycle 32 : bit 31 of rs1
  signal result       : std_logic;                -- Cycle 33

  signal acc_r        : std_logic_vector(31 downto 0);  -- High word
  signal rs1_signed   : std_logic;                      -- MULH, MULHSU
  signal rs2_signed   : std_logic;                      -- MULH

  -- One adder : add_a + add_b, or add_a - add_b
  signal add_a        : unsigned(32 downto 0);
  signal add_b        : unsigned(32 downto 0);
  signal sub          : std_logic;
  signal sum          : unsigned(32 downto 0);
begin

  op         <= to_bitvector(op_i);
  rs1_signed <= '1' when op = F3_MULH or op = F3_MULHSU else '0';
  rs2_signed <= '1' when op = F3_MULH                   else '0';

  setup      <= '1' when cnt_r = 0    else '0';
  last_step  <= '1' when cnt_r = 32   else '0';
  result     <= '1' when cnt_r = LAST else '0';
  step       <= not (setup or result);

  --------------------------------------------------------------------
  -- Adder : a step adds rs2 (or 0) to acc_r ; the result cycle passes
  -- the selected word (0 + word)
  --------------------------------------------------------------------
  process(all)
  begin
    add_a <= (others => '0');
    add_b <= (others => '0');
    sub   <= '0';

    if step = '1' then
      add_a <= unsigned((acc_r(31) and rs2_signed) & acc_r);
      if lo_i(0) = '1' then
        add_b <= unsigned((rs2_i(31) and rs2_signed) & rs2_i);
        sub   <= last_step and rs1_signed;
      end if;
    elsif result = '1' then
      if op = F3_MUL then
        add_b <= unsigned('0' & lo_i);
      else
        add_b <= unsigned('0' & acc_r);
      end if;
    end if;
  end process;

  -- add_a - add_b = add_a + not add_b + 1
  sum <= add_a + unsigned(std_logic_vector(add_b) xor sub) + sub;

  --------------------------------------------------------------------
  -- Low word (alu_res_r) : the bit that leaves acc_r comes in from above
  --------------------------------------------------------------------
  lo_o   <= std_logic_vector(sum(0) & unsigned(lo_i(31 downto 1))) when step   = '1' else
            std_logic_vector(sum(31 downto 0))                     when result = '1' else
            lo_i;
  done_o <= result;

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      cnt_r <= 0;
      acc_r <= (others => '0');
    elsif rising_edge(clk_i) then
      if run_i = '1' and result = '0' then
        cnt_r <= cnt_r + 1;
      else
        cnt_r <= 0;
      end if;

      if setup = '1' then
        acc_r <= (others => '0');
      elsif step = '1' then
        acc_r <= std_logic_vector(sum(32 downto 1));
      end if;
    end if;
  end process;

end architecture behavioural;
