-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    :
-------------------------------------------------------------------------------
-- File       : WardRV_fsm_muldiv.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Multiplications of Zmmul (MUL, MULH, MULHSU, MULHU) and, with
-- DIV, divisions of the M extension (DIV, DIVU, REM, REMU) of WardRV_fsm.
-- No adder of its own : it drives the ALU of WardRV_fsm, one bit per ALU
-- operation (32 / ALU_WIDTH cycles each).
--
-- The 64-bit register {acc_r, lo} : lo is alu_res_r of WardRV_fsm (rs1 at the
-- start, read on lo_i), acc_r is the high word. rs2 stays on the read port of
-- the register file in S_EXECUTE. The ALU sources : A is acc_r (alu_src_a_o)
-- or lo (alu_a_lo_o) ; B is rs2 or 0 (alu_b_rs2_o,
-- else the immediate of an R-type instruction : 0). The ALU gets its controls
-- from the registers of the decoder, as for every instruction : at the end of
-- each ALU operation, this unit gives the controls of the next one (alu_*_o
-- with alu_load_o), which the decoder registers ; nothing is computed in
-- front of the adder. Every operation is a sum : the sources and their
-- inversions (a - b : b inverted ; b - a : a inverted). Phases, one ALU operation each :
--   start               : the ALU result is not used ; the controls of the
--                    first operation are loaded (they depend on rs1)
--   setup  (DIV, REM)   : lo <= |rs1| (0 - rs1 when rs1 < 0 : source A inverted)
--   step x 32           : one bit of rs1
--     multiplication : the low bit first (shift and add),
--                    {acc_r, lo} <= (acc_r + (lo(0) ? rs2 : 0)) & lo >> 1.
--                    acc_r is written shifted by one bit as the slices come
--                    (the bit 0 of slice k goes to the bit above slice k-1,
--                    already read) ; the bit 32 of the sum (top) comes from
--                    the carry out. In the last step rs1(31) has a weight of
--                    -2^31 when rs1 is signed (MULH, MULHSU) : rs2 is
--                    subtracted. With a signed rs2 (MULH), acc_r and rs2 are
--                    sign extended to 33 bits.
--     division : the high bit first, non-restoring : the remainder R (33
--                    bits, its sign in rneg_r) <= 2R + lo(31) - |rs2| when
--                    R >= 0, else 2R + lo(31) + |rs2| ; the bit of the
--                    quotient is 1 when the new R >= 0 (lo <= lo << 1 | q).
--                    acc_r holds 2R + lo(31), the source A of the step :
--                    the result R of a step is written shifted by one bit,
--                    with the next bit of lo below it (its bit 31, shifted
--                    out, is kept in r31_r : the bit 32 of the source A).
--                    With slices, the high bit of slice k is written in the
--                    bit 0 of slice k+1 one cycle later, once this slice is
--                    read (link_r). The last step writes R as it is (the
--                    remainder). A signed negative rs2 is added instead of
--                    subtracted (and the opposite).
--   fix    (REM, REMU)  : R + |rs2|, written in acc_r when R < 0 (the remainder)
--   result              : lo <= lo (DIV) or acc_r (MULH, MULHSU, MULHU, REM,
--                    REMU), negated (source A inverted) for a signed division : the
--                    quotient when the signs of rs1 and rs2 differ (not for a
--                    division by zero), the remainder when rs1 < 0. MUL and
--                    DIVU have no result phase : lo is the result.
-- An operation takes 33 (MUL, DIVU), 34 (MULH, MULHSU, MULHU), 35 (DIV, REMU)
-- or 36 (REM) ALU operations. Division by zero : quotient all ones, remainder
-- rs1 ; overflow (-2^31 / -1) : quotient -2^31, remainder 0 (the values of
-- the M extension, no trap).
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-12-20  1.0      mrosiere Created : Zmmul, multi-cycle
-- 2026-12-20  1.1      mrosiere Generic DIV : DIV, DIVU, REM, REMU (restoring
--                               division on the same adder)
-- 2026-12-20  1.2      mrosiere No adder : the ALU of WardRV_fsm computes the
--                               steps (generic ALU_WIDTH) ; non-restoring
--                               division ; no result phase for MUL and DIVU
-- 2026-12-20  1.3      mrosiere Quotient not negated when its bit 31 is set
--                               (division by zero) instead of a zero test of rs2
-- 2026-12-22  1.4      mrosiere Maximum frequency : the controls of the ALU are
--                               given one operation ahead (alu_load_o) and
--                               registered by the decoder, not computed in
--                               front of the adder ; phase start (one ALU
--                               operation more) ; inversions of the sources
--                               instead of an ALU operation ; the sign of the
--                               remainder (end of the adder) reaches the
--                               inversion of the next step through one gate ;
--                               fix : R + |rs2| always computed, written when
--                               R < 0 ; the bit of the quotient goes straight
--                               to bit 0 of alu_res_r (q_o) ; bit 0 of the sum
--                               before the result multiplexer (alu_sum_0_i)
-- 2026-12-22  1.5      mrosiere Division : the remainder is written already
--                               shifted in acc_r (2R + the next bit of lo) : the
--                               source A is acc_r for every operation, no
--                               shifted source in front of the adder ; the sum
--                               of the ALU before its result multiplexer
--                               (alu_sum_i, was alu_res_i and alu_sum_0_i)
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.RV_pkg.all;

entity WardRV_fsm_muldiv is
  generic (
    ALU_WIDTH      : positive := 32;                              -- Bits computed by the ALU per cycle (8 or 32)
    DIV            : boolean  := false                            -- Divisions (M extension), else multiplications only (Zmmul)
  );
  port (
    clk_i          : in  std_logic;                               -- Clock
    arst_b_i       : in  std_logic;                               -- Asynchronous reset, active low

    run_i          : in  std_logic;                               -- S_EXECUTE of a multiplication / division ('0' : back to the start)
    op_i           : in  std_logic_vector(2 downto 0);            -- funct3 : F3_MUL ... F3_MULHU, with DIV F3_DIV ... F3_REMU
    lo_i           : in  std_logic_vector(31 downto 0);           -- alu_res_r : rs1 at the start, then the low word
    rs2_i          : in  std_logic_vector(31 downto 0);           -- rs2, the same during the operation

    -- ALU of WardRV_fsm : controls of the next operation, registered by the
    -- decoder at the end of the operation in progress (alu_load_o)
    alu_load_o     : out std_logic;                               -- Last cycle of an ALU operation : the controls below are loaded
    alu_inv_a_o    : out std_logic;                               -- Source A inverted (source B - source A)
    alu_inv_b_o    : out std_logic;                               -- Source B inverted (source A - source B)
    alu_a_lo_o     : out std_logic;                               -- Source A : '1' lo (alu_res_r), '0' alu_src_a_o
    alu_b_rs2_o    : out std_logic;                               -- Source B : '1' rs2, '0' 0
    alu_src_a_o    : out std_logic_vector(31 downto 0);           -- Source A : acc_r
    alu_sum_i      : in  std_logic_vector(ALU_WIDTH-1 downto 0);  -- One slice of the sum, before the result multiplexer of the ALU (every operation is a sum : not behind the shifter)
    alu_slice_en_i : in  std_logic_vector(32/ALU_WIDTH-1 downto 0); -- Slice of alu_sum_i (one-hot)
    alu_done_i     : in  std_logic;                               -- Last cycle of the ALU operation
    alu_carry_i    : in  std_logic;                               -- No carry out (valid with alu_done_i)

    -- alu_res_r : written by the ALU in the setup and result phases
    lo_keep_o      : out std_logic;                               -- alu_res_r kept (steps, fix)
    lo_we_o        : out std_logic;                               -- End of a step : alu_res_r <= lo_o
    lo_o           : out std_logic_vector(31 downto 0);           -- lo shifted by one bit (division : without the bit of the quotient)
    q_we_o         : out std_logic;                               -- End of a step of a division : alu_res_r(0) <= q_o
    q_o            : out std_logic;                               -- Bit of the quotient (from the carry out of the ALU : straight to its register)
    done_o         : out std_logic                                -- Last cycle of the operation
  );
end entity WardRV_fsm_muldiv;

architecture behavioural of WardRV_fsm_muldiv is
  constant W         : positive := ALU_WIDTH;
  constant NB_SLICES : positive := 32 / ALU_WIDTH;

  type phase_t is (P_START, P_SETUP, P_STEP, P_FIX, P_RESULT);

  signal op          : bit_vector(2 downto 0);
  signal phase_r     : phase_t;
  signal phase_next  : phase_t;                        -- Phase of the next ALU operation
  signal cnt_r       : unsigned(4 downto 0);           -- Step (bit of rs1)
  signal start       : std_logic;
  signal setup       : std_logic;
  signal step        : std_logic;
  signal last_step   : std_logic;
  signal fix         : std_logic;
  signal result      : std_logic;
  signal no_result   : std_logic;                      -- MUL, DIVU : lo is the result after the steps

  signal acc_r       : std_logic_vector(31 downto 0);  -- High word (division : 2R + lo(31) during the steps, then the remainder R)
  signal r31_r       : std_logic;                      -- Division : bit 31 of R, shifted out of acc_r (bit 32 of the source A)
  signal a32         : std_logic;                      -- Bit 32 of the source A of a step
  signal rs1_signed  : std_logic;                      -- MULH, MULHSU
  signal rs2_signed  : std_logic;                      -- MULH, DIV, REM : rs2 sign extended to 33 bits
  -- Controls of the next ALU operation
  signal inv_a_next  : std_logic;                      -- Source A inverted : b - a
  signal inv_b_next  : std_logic;                      -- Source B inverted : a - b
  signal inv_b_early : std_logic;                      -- inv_b_next when the remainder of this step is not negative
  signal inv_b_flip  : std_logic;                      -- inv_b_next is the opposite when it is negative (next step of a division)
  signal top_early   : std_logic;                      -- top without the carry out of the ALU
  signal a_lo_next   : std_logic;                      -- Source A : lo
  signal b_rs2_next  : std_logic;                      -- Source B : rs2, else 0
  -- Controls of the ALU operation in progress (the ones the decoder holds)
  signal b_rs2_r     : std_logic;                      -- Source B : rs2, else 0
  signal sub_r       : std_logic;                      -- Source B inverted
  signal top         : std_logic;                      -- Bit 32 of the sum of a step (valid with alu_done_i)
  signal s0          : std_logic;                      -- Bit 0 of the sum (multiplication : to lo(31))
  signal s0_r        : std_logic;

  -- Division (DIV)
  signal is_div      : std_logic;                      -- DIV, DIVU, REM, REMU
  signal div_signed  : std_logic;                      -- DIV, REM
  signal is_rem      : std_logic;                      -- REM, REMU
  signal rs2_neg     : std_logic;                      -- Signed division by a negative rs2
  signal rs1_neg     : std_logic;                      -- Setup : signed division of a negative rs1
  signal rs1_neg_r   : std_logic;
  signal rneg_r      : std_logic;                      -- The remainder R is negative (after the last step : fix)
  signal neg_res     : std_logic;                      -- Result (the next operation) : negated
  signal link_r      : std_logic;                      -- Division : high bit of the previous slice of R (to the bit 0 of this slice)

  -- top is known at the end of the adder (its carry out) : what is computed
  -- from registers is kept apart (attribute keep : the synthesis does not
  -- merge it with the logic around it), top crosses one gate to the
  -- inversion of the next step
  attribute keep                : boolean;
  attribute keep of inv_b_early : signal is true;
  attribute keep of inv_b_flip  : signal is true;
  attribute keep of top_early   : signal is true;
begin

  op         <= to_bitvector(op_i);
  rs1_signed <= '1' when op = F3_MULH or op = F3_MULHSU else '0';
  rs2_signed <= '1' when op = F3_MULH                   else div_signed;

  start      <= '1' when phase_r = P_START  else '0';
  setup      <= '1' when phase_r = P_SETUP  else '0';
  step       <= '1' when phase_r = P_STEP   else '0';
  fix        <= '1' when phase_r = P_FIX    else '0';
  result     <= '1' when phase_r = P_RESULT else '0';
  last_step  <= step when cnt_r = 31 else '0';
  no_result  <= '1' when op = F3_MUL or (DIV and op = F3_DIVU) else '0';

  --------------------------------------------------------------------
  -- Division : signs, source A of a step, negation of the result
  --------------------------------------------------------------------
  gen_div : if DIV
  generate
    is_div     <= op_i(2);
    div_signed <= '1' when op = F3_DIV or op = F3_REM else '0';
    is_rem     <= op_i(2) and op_i(1);
    rs2_neg    <= div_signed and rs2_i(31);
    rs1_neg    <= div_signed and lo_i(31);
    -- DIV : the quotient |rs1| / |rs2| (lo, result phase) has its bit 31 set
    -- only for a division by zero (all ones, not negated) or for -2^31 / +-1
    -- (2^31, the same once negated) : no zero test of rs2. Known at the end
    -- of the last step, for the controls of the result phase : the bit 31 of
    -- the quotient is then lo(30) (the last step shifts lo by one bit).
    neg_res    <= '1' when (op = F3_DIV and (rs1_neg_r xor rs2_neg) = '1' and lo_i(30) = '0') or
                           (op = F3_REM and  rs1_neg_r = '1') else
                  '0';

  end generate gen_div;

  gen_div_b : if not DIV
  generate
    is_div      <= '0';
    div_signed  <= '0';
    is_rem      <= '0';
    rs2_neg     <= '0';
    rs1_neg     <= '0';
    neg_res     <= '0';
  end generate gen_div_b;

  alu_src_a_o <= acc_r;

  --------------------------------------------------------------------
  -- Phase of the next ALU operation
  --------------------------------------------------------------------
  process(all)
  begin
    phase_next <= phase_r;
    case phase_r is
      when P_START  =>
        if div_signed = '1' then
          phase_next <= P_SETUP;
        else
          phase_next <= P_STEP;
        end if;
      when P_SETUP  =>
        phase_next <= P_STEP;
      when P_STEP   =>
        if last_step = '1' then
          if is_rem = '1' then
            phase_next <= P_FIX;
          elsif no_result = '0' then
            phase_next <= P_RESULT;
          end if;
        end if;
      when P_FIX    =>
        phase_next <= P_RESULT;
      when P_RESULT =>
        null;
    end case;
  end process;

  --------------------------------------------------------------------
  -- ALU operation and sources of the next operation, from registers. The
  -- decoder registers them at the end of the operation in progress. Only
  -- the step that follows a step of a division depends on this operation :
  -- |rs2| is subtracted when its remainder R is not negative, added else
  -- (inv_b_flip : the inversion of source B is the opposite when top = 1).
  --------------------------------------------------------------------
  process(all)
    variable v_bit  : std_logic;  -- Multiplication : bit of rs1 of the next step (lo(0) once lo is shifted)
  begin
    inv_a_next  <= '0';
    inv_b_early <= '0';
    inv_b_flip  <= '0';
    a_lo_next   <= '0';
    b_rs2_next  <= '0';

    if step = '1' then
      v_bit  := lo_i(1);
    else
      v_bit  := lo_i(0);
    end if;

    case phase_next is
      when P_SETUP  =>                        -- 0 - rs1, or rs1 + 0
        a_lo_next     <= '1';
        inv_a_next    <= rs1_neg;
      when P_STEP   =>
        if is_div = '1' then                  -- (2R + lo(31)) -/+ |rs2|
          b_rs2_next  <= '1';
          inv_b_early <= not rs2_neg;
          inv_b_flip  <= step;
        else                                  -- acc_r + rs2 (- rs2 : last step of a signed rs1), or acc_r + 0
          b_rs2_next  <= v_bit;
          if step = '1' and cnt_r = 30 then   -- The next step is the last one
            inv_b_early <= rs1_signed and v_bit;
          end if;
        end if;
      when P_FIX    =>                        -- R + |rs2| (written when R < 0)
        b_rs2_next    <= '1';
        inv_b_early   <= rs2_neg;
      when P_RESULT =>                        -- 0 - word, or word + 0
        a_lo_next     <= is_div and not is_rem;  -- Quotient (DIV), else acc_r
        inv_a_next    <= neg_res;
      when others   =>
        null;
    end case;
  end process;

  inv_b_next  <= inv_b_early xor (inv_b_flip and top);

  alu_load_o  <= run_i and alu_done_i;
  alu_inv_a_o <= inv_a_next;
  alu_inv_b_o <= inv_b_next;
  alu_a_lo_o  <= a_lo_next;
  alu_b_rs2_o <= b_rs2_next;

  -- Bit 32 of a step : the bits 32 of the sources and the carry out of the
  -- ALU. A : acc_r sign extended (MULH), or the bit 31 of R shifted out of
  -- acc_r (division). B : rs2 sign extended (MULH, DIV, REM), inverted with
  -- source B.
  a32       <= r31_r when is_div = '1' else acc_r(31) and rs2_signed;
  top_early <= a32 xor
               ((rs2_i(31) and rs2_signed and b_rs2_r) xor sub_r);
  top       <= top_early xor not alu_carry_i;
  s0  <= alu_sum_i(0) when alu_slice_en_i(0) = '1' else s0_r;

  --------------------------------------------------------------------
  -- Low word (alu_res_r), at the end of a step : multiplication, the bit
  -- that leaves acc_r comes in from above ; division, the bit of the
  -- quotient comes in from below. This bit is known at the end of the adder
  -- (top) : it is not in lo_o (selected with the other values of alu_res_r),
  -- WardRV_fsm writes it in bit 0 through one gate (q_o).
  --------------------------------------------------------------------
  lo_o      <= lo_i(30 downto 0) & '0' when is_div = '1' else
               s0 & lo_i(31 downto 1);
  lo_we_o   <= step and alu_done_i;
  q_we_o    <= step and alu_done_i and is_div;
  q_o       <= not top;
  lo_keep_o <= start or (step and not alu_done_i) or fix;
  done_o    <= alu_done_i and (result or (last_step and no_result));

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      phase_r   <= P_START;
      cnt_r     <= (others => '0');
      acc_r     <= (others => '0');
      s0_r      <= '0';
      link_r    <= '0';
      r31_r     <= '0';
      rs1_neg_r <= '0';
      rneg_r    <= '0';
      b_rs2_r   <= '0';
      sub_r     <= '0';
    elsif rising_edge(clk_i) then
      if alu_slice_en_i(0) = '1' then
        s0_r <= alu_sum_i(0);
      end if;
      link_r <= alu_sum_i(W-1);

      if run_i = '0' then
        phase_r   <= P_START;
        cnt_r     <= (others => '0');
        acc_r     <= (others => '0');
        r31_r     <= '0';
        rs1_neg_r <= '0';
        rneg_r    <= '0';
        b_rs2_r   <= '0';
        sub_r     <= '0';
      else
        -- acc_r, one slice per cycle :
        -- * step of a multiplication : shifted right by one bit
        -- * step of a division : shifted left by one bit, the source A of
        --   the next step (bit 0 : the next bit of lo, lo(30) before lo is
        --   shifted ; bit 0 of the other slices : the high bit of the
        --   previous one, link_r) ; the last step : the remainder as it is
        -- * fix : the result, when the remainder is negative
        for k in 0 to NB_SLICES-1 loop
          if alu_slice_en_i(k) = '1' then
            if step = '1' and is_div = '0' then
              acc_r(W*k+W-2 downto W*k) <= alu_sum_i(W-1 downto 1);
            elsif step = '1' and last_step = '0' then
              acc_r(W*k+W-1 downto W*k+1) <= alu_sum_i(W-2 downto 0);
              if k = 0 then
                acc_r(0)   <= lo_i(30);
              else
                acc_r(W*k) <= link_r;
              end if;
            elsif step = '1' or (fix = '1' and rneg_r = '1') then
              acc_r(W*k+W-1 downto W*k) <= alu_sum_i;
            end if;
          end if;
        end loop;
        for k in 1 to NB_SLICES-1 loop  -- Bit 0 of the slice : above the previous slice
          if alu_slice_en_i(k) = '1' and step = '1' and is_div = '0' then
            acc_r(W*k-1) <= alu_sum_i(0);
          end if;
        end loop;

        -- End of an ALU operation : next phase, with its controls (the
        -- same as the ones the decoder registers)
        if alu_done_i = '1' then
          phase_r   <= phase_next;
          b_rs2_r   <= b_rs2_next;
          sub_r     <= inv_b_next;

          if start = '1' then
            rs1_neg_r <= rs1_neg;
          end if;
          -- Division : the source A of the first step is lo(31) (R = 0), the
          -- bit 31 of rs1 (unsigned) or of |rs1|, the result of the setup
          if is_div = '1' and start = '1' and div_signed = '0' then
            acc_r(0)    <= lo_i(31);
          end if;
          if setup = '1' then
            acc_r(0)    <= alu_sum_i(W-1);
          end if;
          if step = '1' then
            if is_div = '1' then
              rneg_r    <= top;
              r31_r     <= alu_sum_i(W-1);
            else
              acc_r(31) <= top;
            end if;
            cnt_r     <= cnt_r + 1;
          end if;
        end if;
      end if;
    end if;
  end process;

end architecture behavioural;
