-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : WardRV_fsm_alu.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: 
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-04-06  1.0      mrosiere Created
-- 2026-10-05  1.1      mrosiere Add ALU_CLR (B and not A) for CSRRC/CSRRCI
--                               sign_o is now the signed less-than flag
--                               (N xor V) for ALU_SUB
-- 2026-11-20  1.2      mrosiere One adder for ADD, SUB, SLT and SLTU (flags of the
--                               subtraction for the branches and SLT / SLTU)
-- 2026-11-20  1.3      mrosiere One shifter for SLL, SRL and SRA
-- 2026-12-18  1.4      mrosiere Generic SHIFT_STEP : shifts of 0 to SHIFT_STEP bits
--                               (shamt_i), the shifter is only that wide
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.math_pkg.all;

package WardRV_fsm_alu_pkg is
  -- ALU_CLR : bit clear, res = src_b and not src_a (CSRRC / CSRRCI)
  type alu_op_t is (ALU_ADD, ALU_SUB,ALU_SLL, ALU_SLT, ALU_SLTU, ALU_XOR, ALU_SRL, ALU_SRA, ALU_OR, ALU_AND, ALU_CLR
                    --, ALU_PASS_B
                    );

  -- Bits of the shift amount of a cycle : 0 to SHIFT_STEP (0 to 31 for 32)
  function shamt_width(shift_step : positive) return positive;
end package WardRV_fsm_alu_pkg;

package body WardRV_fsm_alu_pkg is
  function shamt_width(shift_step : positive) return positive is
  begin
    if shift_step >= 32 then
      return 5;
    else
      return log2(shift_step) + 1;
    end if;
  end function;
end package body WardRV_fsm_alu_pkg;

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_fsm_alu_pkg.all;
use     asylum.logic_pkg.all;

entity WardRV_fsm_alu is
  generic (
    SHIFT_STEP : positive := 32  -- Largest shift of a cycle (1, 2, 4, 8, 16 or 32)
  );
  port (
    src_a_i : in  std_logic_vector(31 downto 0);
    src_b_i : in  std_logic_vector(31 downto 0);
    shamt_i : in  std_logic_vector(shamt_width(SHIFT_STEP)-1 downto 0); -- Shift amount (src_b(4:0), or a part of it : see WardRV_fsm)
    op_i    : in  alu_op_t;
    res_o   : out std_logic_vector(31 downto 0);
    zero_o  : out std_logic;
    sign_o  : out std_logic; -- signed   (src_a < src_b), every op but ALU_ADD
    carry_o : out std_logic  -- unsigned (src_a < src_b) (borrow), every op but ALU_ADD
  );
end entity WardRV_fsm_alu;

architecture behavioural of WardRV_fsm_alu is
  -- One adder for ADD, SUB, SLT and SLTU : src_a - src_b = src_a + not src_b + 1
  signal sub      : std_logic;                     -- '1' : subtraction
  signal sum      : unsigned(32 downto 0);         -- bit 32 : carry out
  signal lt_u     : std_logic;                     -- unsigned src_a < src_b
  signal lt_s     : std_logic;                     -- signed   src_a < src_b
  -- One shifter for SLL, SRL and SRA
  signal fill     : std_logic;                     -- Bit shifted in : src_a(31) for SRA, else '0'
  signal shift_in : std_logic_vector(31 downto 0); -- src_a, bit-reversed for SLL
  signal shifted  : std_logic_vector(32 downto 0);
  signal res      : std_logic_vector(31 downto 0);
begin

  sub  <= '0' when op_i = ALU_ADD else '1';
  sum  <= unsigned('0' & src_a_i) + unsigned('0' & (src_b_i xor sub)) + sub;

  -- No carry out of the subtraction : borrow, unsigned less-than
  lt_u <= not sum(32);
  -- Signed less-than : the sign of src_a when the signs differ (the
  -- difference may overflow), else the sign of the difference
  lt_s <= src_a_i(31) when src_a_i(31) /= src_b_i(31) else sum(31);

  -- One shifter : a 33-bit arithmetic right shift. shift_right of a signed
  -- copies bit 32 (fill) into the vacated bits : '0' gives SRL, the sign of
  -- src_a gives SRA. SLL uses a << n = reverse(reverse(a) >> n).
  fill     <= src_a_i(31) when op_i = ALU_SRA else '0';
  shift_in <= reverse_bits(src_a_i) when op_i = ALU_SLL else src_a_i;
  shifted  <= std_logic_vector(shift_right(signed(fill & shift_in),
                                           to_integer(unsigned(shamt_i))));

  process(all)
  begin
    res <= (others => '0');

    case op_i is
      when ALU_ADD |
           ALU_SUB    => res    <= std_logic_vector(sum(31 downto 0));
      when ALU_SLT    => res(0) <= lt_s;
      when ALU_SLTU   => res(0) <= lt_u;
      when ALU_SLL    => res    <= reverse_bits(shifted(31 downto 0));
      when ALU_XOR    => res    <= src_a_i xor src_b_i;
      when ALU_SRL |
           ALU_SRA    => res    <= shifted(31 downto 0);
      when ALU_OR     => res    <= src_a_i or  src_b_i;
      when ALU_AND    => res    <= src_a_i and src_b_i;
      when ALU_CLR    => res    <= src_b_i and not src_a_i;
      --when ALU_PASS_B => res    <= src_b_i;
    end case;
  end process;

  res_o   <= res;
  zero_o  <= '1' when res = x"00000000" else '0';
  sign_o  <= lt_s;
  carry_o <= lt_u;

end architecture behavioural;
