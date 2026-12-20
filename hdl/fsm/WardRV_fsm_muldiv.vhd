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
-- the register file in S_EXECUTE. The ALU sources : A is acc_r (alu_src_a_o),
-- acc_r shifted (division) or lo (alu_a_lo_o) ; B is rs2 or 0 (alu_b_rs2_o,
-- else the immediate of an R-type instruction : 0). Phases, one ALU
-- operation each :
--   setup  (DIV, REM)   : lo <= |rs1| (ALU_RSUB 0 - rs1 when rs1 < 0)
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
--                    The ALU reads {acc_r, lo(31)} << 1 : with slices, the
--                    bit that enters slice k is kept in link_r (slice k-1 is
--                    already written). A signed negative rs2 is added instead
--                    of subtracted (and the opposite).
--   fix    (REM, REMU)  : R < 0 : acc_r <= R + |rs2| (the remainder)
--   result              : lo <= lo (DIV) or acc_r (MULH, MULHSU, MULHU, REM,
--                    REMU), negated (ALU_RSUB) for a signed division : the
--                    quotient when the signs of rs1 and rs2 differ (not for a
--                    division by zero), the remainder when rs1 < 0. MUL and
--                    DIVU have no result phase : lo is the result.
-- An operation takes 32 (MUL, DIVU), 33 (MULH, MULHSU, MULHU), 34 (DIV, REMU)
-- or 35 (REM) ALU operations. Division by zero : quotient all ones, remainder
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
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.RV_pkg.all;
use     asylum.WardRV_fsm_alu_pkg.all;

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

    -- ALU of WardRV_fsm
    alu_op_o       : out alu_op_t;                                -- Operation
    alu_a_lo_o     : out std_logic;                               -- Source A : '1' lo (alu_res_r), '0' alu_src_a_o
    alu_src_a_o    : out std_logic_vector(31 downto 0);           -- Source A : acc_r (shifted for a step of a division)
    alu_b_rs2_o    : out std_logic;                               -- Source B : '1' rs2, '0' 0
    alu_res_i      : in  std_logic_vector(ALU_WIDTH-1 downto 0);  -- One slice of the result
    alu_slice_en_i : in  std_logic_vector(32/ALU_WIDTH-1 downto 0); -- Slice of alu_res_i (one-hot)
    alu_done_i     : in  std_logic;                               -- Last cycle of the ALU operation
    alu_carry_i    : in  std_logic;                               -- No carry out (valid with alu_done_i)

    -- alu_res_r : written by the ALU in the setup and result phases
    lo_keep_o      : out std_logic;                               -- alu_res_r kept (steps, fix)
    lo_we_o        : out std_logic;                               -- End of a step : alu_res_r <= lo_o
    lo_o           : out std_logic_vector(31 downto 0);           -- lo shifted by one bit
    done_o         : out std_logic                                -- Last cycle of the operation
  );
end entity WardRV_fsm_muldiv;

architecture behavioural of WardRV_fsm_muldiv is
  constant W         : positive := ALU_WIDTH;
  constant NB_SLICES : positive := 32 / ALU_WIDTH;

  type phase_t is (P_START, P_STEP, P_FIX, P_RESULT);

  signal op          : bit_vector(2 downto 0);
  signal phase_r     : phase_t;                        -- P_START : setup (DIV, REM) or first step
  signal cnt_r       : unsigned(4 downto 0);           -- Step (bit of rs1)
  signal setup       : std_logic;
  signal step        : std_logic;
  signal last_step   : std_logic;
  signal fix         : std_logic;
  signal result      : std_logic;
  signal no_result   : std_logic;                      -- MUL, DIVU : lo is the result after the steps

  signal acc_r       : std_logic_vector(31 downto 0);  -- High word (division : remainder)
  signal rs1_signed  : std_logic;                      -- MULH, MULHSU
  signal rs2_signed  : std_logic;                      -- MULH, DIV, REM : rs2 sign extended to 33 bits
  signal alu_op      : alu_op_t;
  signal b_rs2       : std_logic;                      -- Source B : rs2, else 0
  signal sub         : std_logic;                      -- ALU_SUB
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
  signal rneg_r      : std_logic;                      -- The remainder R is negative
  signal neg_res     : std_logic;                      -- Result : negated
  signal shifted     : std_logic_vector(31 downto 0);  -- {acc_r, lo(31)} << 1, the bits that enter a slice from link_r
  signal link_r      : std_logic;                      -- High bit of acc_r in the previous slice
begin

  op         <= to_bitvector(op_i);
  rs1_signed <= '1' when op = F3_MULH or op = F3_MULHSU else '0';
  rs2_signed <= '1' when op = F3_MULH                   else div_signed;

  setup      <= '1' when phase_r = P_START  and div_signed = '1' else '0';
  step       <= '1' when phase_r = P_STEP   or (phase_r = P_START and div_signed = '0') else '0';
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
    -- (2^31, the same once negated) : no zero test of rs2
    neg_res    <= '1' when (op = F3_DIV and (rs1_neg_r xor rs2_neg) = '1' and lo_i(31) = '0') or
                           (op = F3_REM and  rs1_neg_r = '1') else
                  '0';

    -- 2R + lo(31) : bit 0 of slice k (k > 0) is the high bit of slice k-1
    -- of acc_r, before the step wrote it (link_r)
    process(all)
    begin
      shifted <= acc_r(30 downto 0) & lo_i(31);
      for k in 1 to NB_SLICES-1 loop
        shifted(W*k) <= link_r;
      end loop;
    end process;
    alu_src_a_o <= shifted when step = '1' and is_div = '1' else acc_r;
  end generate gen_div;

  gen_div_b : if not DIV
  generate
    is_div      <= '0';
    div_signed  <= '0';
    is_rem      <= '0';
    rs2_neg     <= '0';
    rs1_neg     <= '0';
    neg_res     <= '0';
    shifted     <= (others => '0');
    alu_src_a_o <= acc_r;
  end generate gen_div_b;

  --------------------------------------------------------------------
  -- ALU operation and sources
  --------------------------------------------------------------------
  process(all)
  begin
    alu_op   <= ALU_ADD;
    b_rs2    <= '0';

    if setup = '1' then                     -- 0 - rs1, or rs1 + 0
      if rs1_neg = '1' then
        alu_op   <= ALU_RSUB;
      end if;
    elsif step = '1' and is_div = '1' then  -- 2R -/+ |rs2|
      b_rs2    <= '1';
      if (rneg_r xor rs2_neg) = '0' then
        alu_op   <= ALU_SUB;
      end if;
    elsif step = '1' then                   -- acc_r + rs2 (- rs2 : last step of a signed rs1), or acc_r + 0
      b_rs2    <= lo_i(0);
      if last_step = '1' and rs1_signed = '1' and lo_i(0) = '1' then
        alu_op   <= ALU_SUB;
      end if;
    elsif fix = '1' then                    -- R + |rs2| when R < 0, else R + 0
      b_rs2    <= rneg_r;
      if rs2_neg = '1' then
        alu_op   <= ALU_SUB;
      end if;
    else                                    -- result : 0 - word, or word + 0
      if neg_res = '1' then
        alu_op   <= ALU_RSUB;
      end if;
    end if;
  end process;

  alu_op_o    <= alu_op;
  sub         <= '1' when alu_op = ALU_SUB else '0';
  alu_a_lo_o  <= setup or (result and is_div and not is_rem);  -- rs1 ; quotient (DIV)
  alu_b_rs2_o <= b_rs2;

  -- Bit 32 of a step : the bits 32 of the sources and the carry out of the
  -- ALU. A : acc_r sign extended (MULH ; division : the bit 31 of R shifted
  -- by one). B : rs2 sign extended (MULH, DIV, REM), inverted by ALU_SUB.
  top <= (acc_r(31) and (rs2_signed or is_div)) xor
         ((rs2_i(31) and rs2_signed and b_rs2) xor sub) xor
         not alu_carry_i;
  s0  <= alu_res_i(0) when alu_slice_en_i(0) = '1' else s0_r;

  --------------------------------------------------------------------
  -- Low word (alu_res_r), at the end of a step : multiplication, the bit
  -- that leaves acc_r comes in from above ; division, the bit of the
  -- quotient comes in from below
  --------------------------------------------------------------------
  lo_o      <= lo_i(30 downto 0) & not top when is_div = '1' else
               s0 & lo_i(31 downto 1);
  lo_we_o   <= step and alu_done_i;
  lo_keep_o <= (step and not alu_done_i) or fix;
  done_o    <= alu_done_i and (result or (last_step and no_result));

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      phase_r   <= P_START;
      cnt_r     <= (others => '0');
      acc_r     <= (others => '0');
      s0_r      <= '0';
      link_r    <= '0';
      rs1_neg_r <= '0';
      rneg_r    <= '0';
    elsif rising_edge(clk_i) then
      if alu_slice_en_i(0) = '1' then
        s0_r <= alu_res_i(0);
      end if;
      link_r <= '0';
      for k in 0 to NB_SLICES-1 loop
        if alu_slice_en_i(k) = '1' then
          link_r <= acc_r(W*k+W-1);
        end if;
      end loop;

      if run_i = '0' then
        phase_r   <= P_START;
        cnt_r     <= (others => '0');
        acc_r     <= (others => '0');
        rs1_neg_r <= '0';
        rneg_r    <= '0';
      else
        -- acc_r, one slice per cycle : shifted by one bit (step of a
        -- multiplication), or the result (step of a division, fix)
        for k in 0 to NB_SLICES-1 loop
          if alu_slice_en_i(k) = '1' then
            if step = '1' and is_div = '0' then
              acc_r(W*k+W-2 downto W*k) <= alu_res_i(W-1 downto 1);
            elsif step = '1' or fix = '1' then
              acc_r(W*k+W-1 downto W*k) <= alu_res_i;
            end if;
          end if;
        end loop;
        for k in 1 to NB_SLICES-1 loop  -- Bit 0 of the slice : above the previous slice
          if alu_slice_en_i(k) = '1' and step = '1' and is_div = '0' then
            acc_r(W*k-1) <= alu_res_i(0);
          end if;
        end loop;

        if alu_done_i = '1' then
          if setup = '1' then
            rs1_neg_r <= rs1_neg;
            phase_r   <= P_STEP;
          elsif step = '1' then
            if is_div = '1' then
              rneg_r    <= top;
            else
              acc_r(31) <= top;
            end if;
            cnt_r     <= cnt_r + 1;
            phase_r   <= P_STEP;
            if last_step = '1' then
              if is_rem = '1' then
                phase_r <= P_FIX;
              elsif no_result = '0' then
                phase_r <= P_RESULT;
              end if;
            end if;
          elsif fix = '1' then
            phase_r   <= P_RESULT;
          end if;
        end if;
      end if;
    end if;
  end process;

end architecture behavioural;
