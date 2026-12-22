-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : WardRV_fsm_alu.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Multi-cycle ALU of WardRV_fsm. It computes ALU_WIDTH bits
-- per cycle (a slice) : an operation takes 32 / ALU_WIDTH cycles, the low
-- slice first (carry), the high slice first for SRL / SRA (bits shifted in
-- from above). Between two slices the ALU keeps the carry, the equality and
-- the "link" : the bits shifted from one slice into the next (the carry of
-- a shift). A shift moves SHIFT_STEP bits at most per pass of the slices :
-- a longer shift makes more passes (the source of the next pass is the
-- result of the previous one, kept by WardRV_fsm in alu_res_r).
-- slice_en_o gives the slice of res_o, done_o marks the last cycle of the
-- operation. The sources must stay the same during an operation (except
-- the slices already computed : each slice is read once). With ALU_WIDTH =
-- SHIFT_STEP = 32 the ALU has no register : one cycle, done_o is always '1'.
-- The operands can be inverted (inv_a_i, inv_b_i) : src_a - src_b is the sum
-- with src_b inverted, src_b - src_a (the negations of the divisions
-- of WardRV_fsm_muldiv) with src_a inverted, and the bit clear of CSRRC /
-- CSRRCI (src_b and not src_a) is ALU_AND with src_a inverted.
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
-- 2026-12-18  1.5      mrosiere Generic ALU_WIDTH : one slice per cycle, carry
--                               and shifted bits linked between the slices
-- 2026-12-19  1.6      mrosiere Multi-cycle ALU : the slices (counter, carry,
--                               shifted bits, zero flag) and the passes of a
--                               shift are inside the ALU, done_o at the end,
--                               be_o : slice enable of res_o
-- 2026-12-19  1.7      mrosiere be_o renamed slice_en_o ; comments (run_i,
--                               link, shifter)
-- 2026-12-20  1.8      mrosiere Generic RSUB : ALU_RSUB (src_b - src_a)
-- 2026-12-21  1.9      mrosiere equal_o (was zero_o) : src_a = src_b, from a xor
--                               b (the XOR of the logic operations) instead of
--                               the result : it does not wait for the sum
--                               sum_low_o : bits 1..0 of the sum, before the
--                               result multiplexer (misaligned address)
-- 2026-12-21  1.10     mrosiere Result multiplexer in two stages : the operations
--                               that are not a sum (res_other, attribute keep),
--                               then the sum, which arrives last
-- 2026-12-21  1.15     mrosiere inv_a_i, inv_b_i (was sub_i, and the decoding of
--                               ALU_RSUB) : inversions of the operands ;
--                               ALU_CLR removed : ALU_AND with inv_a_i (one
--                               operation less in the result multiplexer) ;
--                               generic RSUB removed
-- 2026-12-22  1.18     mrosiere sum_o (was sum_low_o : its bits 1..0) : the sum
--                               before the result multiplexer, for
--                               WardRV_fsm_muldiv
-- 2026-12-22  1.17     mrosiere ALU_RSUB removed (a multiplication / division
--                               gives the inversions of the sources)
-- 2026-12-22  1.16     mrosiere SHIFT_STEP = 1 : a pass is one multiplexer per
--                               bit (shifted_1), without the bit reversals of
--                               the shifter
-- 2026-12-21  1.14     mrosiere cmp_signed_i : carry_o is the signed comparison
--                               (most significant bits of the operands inverted
--                               in front of the adder) ; sign_o removed
-- 2026-12-21  1.13     mrosiere src_shift_i : the operand of a shift, a
--                               register (not behind the multiplexer of
--                               source A)
-- 2026-12-21  1.12     mrosiere ALU_SLT, ALU_SLTU removed : a comparison is
--                               ALU_SUB and its flag (sign_o, carry_o), as for a
--                               branch : the carry does not cross the result
--                               multiplexer
-- 2026-12-21  1.11     mrosiere sub_i : the subtraction is an input (a register
--                               of the decoder), not decoded from op_i before
--                               the adder
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;

package WardRV_fsm_alu_pkg is
  -- ALU_ADD, ALU_SUB : the sum (the operands inverted by inv_a_i, inv_b_i : src_a - src_b,
  --                    or src_b - src_a for a multiplication / division)
  -- ALU_AND                    : src_a and src_b ; with inv_a_i, the bit clear src_b and not src_a (CSRRC / CSRRCI)
  type alu_op_t is (ALU_ADD, ALU_SUB,ALU_SLL, ALU_XOR, ALU_SRL, ALU_SRA, ALU_OR, ALU_AND);
end package WardRV_fsm_alu_pkg;

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_fsm_alu_pkg.all;
use     asylum.logic_pkg.all;
use     asylum.math_pkg.all;

entity WardRV_fsm_alu is
  generic (
    ALU_WIDTH  : positive := 32;                                -- Bits computed per cycle (8 or 32)
    SHIFT_STEP : positive := 32                                 -- Largest shift of a pass (1, 2, 4, 8, 16 or 32), limited to ALU_WIDTH
  );
  port (
    clk_i      : in  std_logic;                                 -- Clock
    arst_b_i   : in  std_logic;                                 -- Asynchronous reset, active low

    -- Operation
    run_i      : in  std_logic;                                 -- '1' : computing (slice counter back to 0 after done_o), '0' : idle
    op_i       : in  alu_op_t;                                  -- Operation
    cmp_signed_i : in  std_logic;                               -- '1' : carry_o is the signed comparison (the most significant bits of the operands are inverted in front of the adder : src_a < src_b signed = unsigned with these bits inverted)
    inv_a_i    : in  std_logic;                                 -- '1' : src_a inverted (a sum : src_b - src_a ; ALU_AND : bit clear, src_b and not src_a)
    inv_b_i    : in  std_logic;                                 -- '1' : src_b inverted (ALU_SUB : src_a - src_b, and its comparison flags)
    src_a_i    : in  std_logic_vector(31 downto 0);             -- Operand A
    src_b_i    : in  std_logic_vector(31 downto 0);             -- Operand B (a shift : the amount in src_b_i(4:0))
    src_shift_i: in  std_logic_vector(31 downto 0);             -- Operand of a shift : rs1, then the result of the previous pass (alu_res_r, not behind the multiplexer of source A)

    -- Result : one slice per cycle
    res_o      : out std_logic_vector(ALU_WIDTH-1 downto 0);    -- One slice of the result
    slice_en_o : out std_logic_vector(32/ALU_WIDTH-1 downto 0); -- Slice of res_o : one bit per slice, one-hot (bit 0 : low slice)
    done_o     : out std_logic;                                 -- Last cycle of the operation (last slice of the last pass)

    -- Flags of the whole operation, valid with done_o
    equal_o    : out std_logic;                                 -- src_a = src_b (BEQ / BNE)
    sum_o      : out std_logic_vector(ALU_WIDTH-1 downto 0);    -- The sum (of the slice), before the result multiplexer : its bits 1..0 (misaligned address), a multiplication / division
    carry_o    : out std_logic                                  -- src_a < src_b (borrow) : unsigned, or signed with cmp_signed_i ; every op but ALU_ADD
  );
end entity WardRV_fsm_alu;

architecture behavioural of WardRV_fsm_alu is
  constant W         : positive := ALU_WIDTH;
  constant NB_SLICES : positive := 32 / ALU_WIDTH;
  -- A pass of a shift moves the bits of a slice to the next one at most
  constant STEP      : positive := minimum(SHIFT_STEP, ALU_WIDTH);

  -- Bits of the shift amount of a pass : 0 to STEP (0 to 31 for 32)
  function shamt_width return positive is
  begin
    if STEP >= 32 then
      return 5;
    end if;
    return log2(STEP) + 1;
  end function;

  -- Width of the link (bits shifted in) : the bits of the previous slice,
  -- or one copy of the fill bit with one slice (the arithmetic shift copies
  -- it into every vacated bit)
  function link_bits return positive is
  begin
    if ALU_WIDTH = 32 then
      return 1;
    end if;
    return STEP;
  end function;
  constant L         : positive := link_bits;

  -- Slices
  signal slice_r    : natural range 0 to NB_SLICES-1;      -- Slice counter : cycle of the pass (0 : first)
  signal slice_idx  : natural range 0 to NB_SLICES-1;      -- Slice computed in this cycle
  signal first      : std_logic;                            -- First slice of a pass
  signal last       : std_logic;                            -- Last slice of a pass
  signal a          : std_logic_vector(W-1 downto 0);       -- The slices of src_a_i and src_b_i
  signal b          : std_logic_vector(W-1 downto 0);
  signal sh         : std_logic_vector(W-1 downto 0);       -- The slice of src_shift_i
  signal cout_r     : std_logic;                            -- Carry of the previous slice
  signal link_out   : std_logic_vector(STEP-1 downto 0);    -- Bits that leave this slice
  signal link_r     : std_logic_vector(STEP-1 downto 0);    -- Bits that left the previous slice
  signal equal_all  : std_logic;                            -- The slices of src_a and src_b are equal
  signal equal_r    : std_logic;

  -- Passes of a shift
  signal is_shift   : std_logic;
  signal shamt      : std_logic_vector(shamt_width-1 downto 0); -- Shift amount of this pass
  signal busy       : std_logic;                            -- The shift needs another pass

  -- One adder for the sums (src_a + src_b, src_a - src_b, src_b - src_a) and the comparisons : src_a - src_b = src_a + not src_b + 1
  signal cin        : std_logic;
  signal sum        : unsigned(W downto 0);                 -- bit W : carry out
  signal a_add      : std_logic_vector(W-1 downto 0);       -- Operands of the adder
  signal b_add      : std_logic_vector(W-1 downto 0);
  signal lt_u       : std_logic;                            -- src_a < src_b (unsigned, or signed with cmp_signed_i)
  -- One shifter for SLL, SRL and SRA
  signal fill       : std_logic;                            -- Bit shifted in : src_shift(31) for SRA, else '0'
  signal link       : std_logic_vector(L-1 downto 0);       -- Bits shifted in
  signal link_in    : std_logic_vector(L-1 downto 0);       -- link, bit-reversed for SLL
  signal shift_in   : std_logic_vector(W-1 downto 0);       -- src_shift, bit-reversed for SLL
  signal shift_word : std_logic_vector(L+W-1 downto 0);     -- link above src_shift
  signal shifted    : std_logic_vector(L+W-1 downto 0);
  signal shifted_1  : std_logic_vector(W-1 downto 0);       -- STEP = 1 : result of the pass (0 or 1 bit)
  signal res        : std_logic_vector(W-1 downto 0);
  signal res_other  : std_logic_vector(W-1 downto 0);       -- Result of the operations that are not a sum
  signal is_sum     : std_logic;                            -- '1' : the result is the sum

  -- The synthesis keeps res_other as it is written (it does not merge it
  -- with the logic around it) : the sum crosses one multiplexer
  attribute keep              : boolean;
  attribute keep of res_other : signal is true;
begin

  assert ALU_WIDTH = 8 or ALU_WIDTH = 32
    report "WardRV_fsm_alu : ALU_WIDTH must be 8 or 32"
    severity failure;

  assert SHIFT_STEP = 1 or SHIFT_STEP = 2 or SHIFT_STEP = 4 or SHIFT_STEP = 8 or SHIFT_STEP = 16 or SHIFT_STEP = 32
    report "WardRV_fsm_alu : SHIFT_STEP must be 1, 2, 4, 8, 16 or 32"
    severity failure;

  --------------------------------------------------------------------
  -- Slices : one per cycle, the low one first, the high one first for
  -- SRL / SRA. The carry, the bits shifted out and the equality of a
  -- slice are kept for the next one.
  --------------------------------------------------------------------
  slice_idx <= NB_SLICES-1 - slice_r when op_i = ALU_SRL or op_i = ALU_SRA else slice_r;
  first     <= '1' when slice_r = 0           else '0';
  last      <= '1' when slice_r = NB_SLICES-1 else '0';

  process(all)
  begin
    a  <= src_a_i(W-1 downto 0);
    b  <= src_b_i(W-1 downto 0);
    sh <= src_shift_i(W-1 downto 0);
    for i in 0 to NB_SLICES-1 loop
      if i = slice_idx then
        a  <= src_a_i(W*i+W-1 downto W*i);
        b  <= src_b_i(W*i+W-1 downto W*i);
        sh <= src_shift_i(W*i+W-1 downto W*i);
      end if;
    end loop;
  end process;

  -- Equality of the sources (BEQ / BNE) : from a xor b (also the result of
  -- ALU_XOR), not from the result of ALU_SUB : the detection does not wait
  -- for the carry of the sum. With slices, all the slices so far (equal_r).
  equal_all  <= (equal_r or first) when unsigned(a xor b) = 0 else '0';

  gen_slices_1 : if NB_SLICES = 1
  generate
    slice_r <= 0;
    cout_r  <= '0';
    link_r  <= (others => '0');
    equal_r  <= '1';
  end generate gen_slices_1;

  gen_slices_n : if NB_SLICES > 1
  generate
    process(clk_i, arst_b_i)
    begin
      if arst_b_i = '0' then
        slice_r <= 0;
        cout_r  <= '0';
        link_r  <= (others => '0');
        equal_r  <= '0';
      elsif rising_edge(clk_i) then
        if run_i = '1' then
          slice_r <= (slice_r + 1) mod NB_SLICES;
        else
          slice_r <= 0;
        end if;
        cout_r  <= sum(W);
        link_r  <= link_out;
        equal_r  <= equal_all;
      end if;
    end process;
  end generate gen_slices_n;

  --------------------------------------------------------------------
  -- Passes of a shift : at most STEP bits per pass, the rest in the next
  -- passes ; one pass with STEP = 32 (the barrel shifter).
  --------------------------------------------------------------------
  is_shift <= '1' when op_i = ALU_SLL or op_i = ALU_SRL or op_i = ALU_SRA else '0';

  gen_shift_1pass : if STEP = 32
  generate
    shamt <= src_b_i(4 downto 0);
    busy  <= '0';
  end generate gen_shift_1pass;

  gen_shift_npass : if STEP < 32
  generate
    signal rem_bits   : unsigned(4 downto 0);  -- Bits left to shift (this pass included)
    signal rem_bits_r : unsigned(4 downto 0);
    signal again_r    : std_logic;             -- Second pass or after
  begin
    rem_bits <= rem_bits_r when again_r = '1' else unsigned(src_b_i(4 downto 0));
    -- min(rem_bits, STEP)
    shamt    <= std_logic_vector(resize(rem_bits, shamt'length)) when rem_bits <= STEP else
                std_logic_vector(to_unsigned(STEP, shamt'length));
    busy     <= run_i and is_shift when rem_bits > STEP else '0';

    process(clk_i, arst_b_i)
    begin
      if arst_b_i = '0' then
        rem_bits_r <= (others => '0');
        again_r    <= '0';
      elsif rising_edge(clk_i) then
        if last = '1' then  -- End of a pass
          rem_bits_r <= rem_bits - resize(unsigned(shamt), 5);
          again_r    <= busy;
        end if;
      end if;
    end process;
  end generate gen_shift_npass;

  --------------------------------------------------------------------
  -- One slice : the adder, the shifter and the logic operations
  --------------------------------------------------------------------
  -- Carry in of a subtraction (one operand inverted) : + 1
  cin   <= (inv_a_i or inv_b_i) when first = '1' else cout_r;
  -- Operands of the adder. A signed comparison is the unsigned one with the
  -- most significant bits of both operands inverted (last slice) : the sum
  -- keeps its bits (the two inversions cancel), only the carry changes, so
  -- one flag (carry_o) gives both comparisons, right after the carry.
  process(all)
  begin
    a_add      <= a xor inv_a_i;
    b_add      <= b xor inv_b_i;
    if cmp_signed_i = '1' and last = '1' then
      a_add(W-1) <= not (a(W-1) xor inv_a_i);
      b_add(W-1) <= not (b(W-1) xor inv_b_i);
    end if;
  end process;
  sum   <= unsigned('0' & a_add) + unsigned('0' & b_add) + cin;

  -- No carry out of the subtraction : borrow, unsigned less-than
  lt_u <= not sum(W);

  -- One shifter, an arithmetic right shift of link & a :
  -- * SRL / SRA : link holds the bits of the slice above ; above src_shift(31),
  --   0 for SRL, the sign for SRA.
  -- * SLL : a << n = reverse(reverse(a) >> n), link holds the bits of the
  --   slice below.
  -- * With one slice, link is one bit : the arithmetic shift copies it into
  --   the vacated bits (the sign extension of SRA). With slices, a pass
  --   shifts by STEP = L bits at most : only the bits of link enter.
  fill       <= sh(W-1) when op_i = ALU_SRA else '0';
  link       <= (others => fill) when first = '1' else link_r(L-1 downto 0);  -- One slice : always the first
  link_in    <= reverse_bits(link) when op_i = ALU_SLL else link;
  shift_in   <= reverse_bits(sh)   when op_i = ALU_SLL else sh;
  shift_word <= link_in & shift_in;
  shifted    <= std_logic_vector(shift_right(signed(shift_word), to_integer(unsigned(shamt))));

  -- A pass of one bit (STEP = 1) needs no shifter : each bit of the result
  -- is its bit (nothing left to shift), the bit below (SLL) or the bit above
  -- (SRL / SRA), with link at the end of the slice : one multiplexer per bit,
  -- without the two bit reversals
  shifted_1  <= sh                         when shamt(0) = '0' else
                sh(W-2 downto 0) & link(0) when op_i = ALU_SLL else
                link(0) & sh(W-1 downto 1);

  -- To the next slice : the bits that leave this slice
  link_out   <= sh(W-1 downto W-STEP) when op_i = ALU_SLL else sh(STEP-1 downto 0);

  process(all)
  begin
    res_other <= (others => '0');

    case op_i is
      when ALU_ADD |
           ALU_SUB    => null;  -- The sum : res
      when ALU_SLL    => res_other    <= shifted_1 when STEP = 1 else reverse_bits(shifted(W-1 downto 0));
      when ALU_XOR    => res_other    <= a xor b;
      when ALU_SRL |
           ALU_SRA    => res_other    <= shifted_1 when STEP = 1 else shifted(W-1 downto 0);
      when ALU_OR     => res_other    <= a or  b;
      when ALU_AND    => res_other    <= (a xor inv_a_i) and b;  -- With inv_a_i : bit clear (b and not a)
    end case;
  end process;

  is_sum   <= '1' when op_i = ALU_ADD or op_i = ALU_SUB else '0';
  res      <= std_logic_vector(sum(W-1 downto 0)) when is_sum = '1' else res_other;

  res_o    <= res;
  sum_o    <= std_logic_vector(sum(W-1 downto 0));
  process(all)
  begin
    slice_en_o            <= (others => '0');
    slice_en_o(slice_idx) <= '1';
  end process;
  done_o  <= last and not busy;
  equal_o  <= equal_all;
  carry_o <= lt_u;

end architecture behavioural;
