-------------------------------------------------------------------------------
-- Title      : WardRV Fetch Unit
-- Project    : WardRV
-------------------------------------------------------------------------------
-- Description:
-- This module handles the Instruction Fetch (IF) stage.
-- It manages the handshake with the instruction memory and latches the
-- incoming instruction into an Instruction Register (inst_r, inst_o). The
-- register file reads rs1 (and rs2 with two read ports) when the instruction
-- arrives : rs1_re_o / rs1_addr_o, rs2_re_o / rs2_addr_o come from the
-- instruction memory (bypass of inst_r, written at the end of this cycle).
--
-- C (compressed instructions, Zca) : the memory still gives words (aligned
-- requests), an instruction starts on any halfword. A compressed instruction
-- (bits 1..0 /= 11) is expanded to its 32-bit instruction when it arrives
-- (expand_c) : the decoder and rs1 see a 32-bit instruction, compressed_o
-- tells the FSM to add 2 to the pc instead of 4. The upper half of the last
-- word read is kept in half_r (buffer) :
--   * pc on a word (pc(1) = 0) : one read, a compressed instruction in the
--     low half or a 32-bit instruction ;
--   * pc on the upper half (pc(1) = 1) : that half comes from half_r when the
--     instruction follows the previous one (seq_i : the last word read is
--     the word of the pc, no read), else from a read. A compressed
--     instruction is complete ; a 32-bit one continues in the next word : a
--     second read (second_r), the instruction is its low half & half_r.
-- A sequence of compressed instructions makes one read per word, a 32-bit
-- instruction across two words one read.
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-04-06  1.0      mrosiere Created
-- 2026-12-19  1.1      mrosiere Request not registered : it goes out in the
--                               cycle before S_FETCH_DECODE
-- 2026-12-19  1.2      mrosiere rs1_re_o, rs1_addr_o : rs1 of the instruction
--                               that arrives (was in WardRV_fsm)
-- 2026-12-21  1.3      mrosiere Generic C : compressed instructions (halfword
--                               buffer, second read, expansion)
-- 2026-12-21  1.4      mrosiere Without C : ready and rs1 from the answer of the
--                               memory alone, as 1.2 (imem_valid_i in them
--                               closed a combinational loop with ALU_WIDTH = 8)
-- 2026-12-21  1.5      mrosiere rs2_re_o, rs2_addr_o : rs2 of the instruction
--                               that arrives (register file with two read ports)
--                               inst_in_o : the instruction that arrives (the
--                               decoder registers its decoding), compressed_in_o
-- 2026-12-22  1.6      mrosiere C : word_next_i, the address of the second read
--                               (from the FSM : pc + 4 of the ALU), no
--                               incrementer
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.WardRV_decode_pkg.all;

entity WardRV_fsm_fetch is
  generic (
    ZICSR           : boolean := true;                   -- Zicsr : the CSR instructions read rs1
    C               : boolean := false                   -- C (Zca) : compressed instructions
  );
  port (
    clk_i           : in  std_logic;                     -- Clock
    arst_b_i        : in  std_logic;                     -- Asynchronous reset, active low

    -- Control from FSM
    imem_valid_i    : in  std_logic;                     -- Request (until the instruction is ready)
    addr_i          : in  std_logic_vector(31 downto 0); -- Address of the instruction (the next pc in the cycle before S_FETCH_DECODE, then the pc)
    fetch_i         : in  std_logic                     := '0';             -- C : S_FETCH_DECODE (the request goes on after the cycle before it)
    pc_i            : in  std_logic_vector(31 downto 0) := (others => '0'); -- C : pc (in S_FETCH_DECODE, the same as addr_i)
    word_next_i     : in  std_logic_vector(31 downto 2) := (others => '0'); -- C : the word after the one of the pc (in S_FETCH_DECODE) : address of the second read
    seq_req_i       : in  std_logic                     := '0';             -- C : the instruction requested follows the previous one (pc + 2, pc + 4), in the cycle before S_FETCH_DECODE
    seq_i           : in  std_logic                     := '0';             -- C : the same, in S_FETCH_DECODE (a register)

    -- Status to FSM
    imem_ready_o    : out std_logic;                     -- The instruction arrives
    inst_o          : out std_logic_vector(31 downto 0); -- The instruction (instruction register, 32 bits)
    inst_in_o       : out std_logic_vector(31 downto 0); -- The instruction that arrives (with imem_ready_o, 32 bits)
    compressed_o    : out std_logic;                     -- C : the instruction is a compressed one (2 bytes)
    compressed_in_o : out std_logic;                     -- C : the instruction that arrives is a compressed one (with imem_ready_o)
    rs1_re_o        : out std_logic;                     -- The instruction that arrives reads rs1
    rs1_addr_o      : out std_logic_vector(4 downto 0);  -- rs1 of the instruction that arrives
    rs2_re_o        : out std_logic;                     -- The instruction that arrives reads rs2
    rs2_addr_o      : out std_logic_vector(4 downto 0);  -- rs2 of the instruction that arrives

    -- Instruction Memory Interface (Bus)
    imem_ini_o      : out imem_ini_t;                    -- Request
    imem_tgt_i      : in  imem_tgt_t                     -- Instruction, ready
  );
end entity WardRV_fsm_fetch;

architecture behavioural of WardRV_fsm_fetch is
  signal inst_r     : std_logic_vector(31 downto 0);     -- Instruction register
  signal inst       : std_logic_vector(31 downto 0);     -- The instruction that arrives (32 bits)
  signal ready      : std_logic;                         -- It arrives (rs1 is read)
  signal inst_we    : std_logic;                         -- Write of the instruction register
begin

  -- Instruction register
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      inst_r     <= (others => '0');
    elsif rising_edge(clk_i) then
      if inst_we = '1' then
        inst_r <= inst;
      end if;
    end if;
  end process;

  inst_o           <= inst_r;
  inst_in_o        <= inst;
  imem_ready_o     <= ready;

  -- Bypass : rs1 of the instruction that arrives (written in inst_r at the
  -- end of the cycle)
  rs1_re_o         <= reads_rs1(inst, ZICSR) and ready;
  rs1_addr_o       <= inst(19 downto 15);
  rs2_re_o         <= reads_rs2(inst) and ready;
  rs2_addr_o       <= inst(24 downto 20);

  --------------------------------------------------------------------
  -- Without C : one read per instruction
  --------------------------------------------------------------------
  gen_c_b : if not C
  generate
    -- The request goes out in the cycle before S_FETCH_DECODE (the cycle that
    -- writes the pc), and is held until the instruction is ready
    -- (ready : the answer of the memory alone, imem_valid_i only in the write
    -- of inst_r : with ALU_WIDTH = 8, imem_valid_i depends on the end of the
    -- ALU operation, which depends on rs2 : a combinational loop through the
    -- read port of the register file)
    imem_ini_o.addr  <= addr_i;
    imem_ini_o.valid <= imem_valid_i;
    ready            <= imem_tgt_i.ready;
    inst_we          <= imem_valid_i and imem_tgt_i.ready;
    inst             <= imem_tgt_i.inst;
    compressed_o     <= '0';
    compressed_in_o  <= '0';
  end generate gen_c_b;

  --------------------------------------------------------------------
  -- C : halfword buffer, second read of a 32-bit instruction across two
  -- words
  --------------------------------------------------------------------
  gen_c : if C
  generate
    signal half_r       : std_logic_vector(15 downto 0); -- Upper half of the last word read
    signal second_r     : std_logic;                     -- Second read : the instruction is the low half of this word & half_r
    signal compressed_r : std_logic;
    signal word         : std_logic_vector(31 downto 0); -- Word read
    signal hit_req      : std_logic;                     -- The half at the requested address is in half_r
    signal hit          : std_logic;                     -- The half at the pc is in half_r (S_FETCH_DECODE)
    signal half         : std_logic_vector(15 downto 0); -- The half at the pc (first read)
    signal half_is_c    : std_logic;                     -- It is a compressed instruction
    signal second       : std_logic;                     -- The bus reads the word after the pc
  begin
    word      <= imem_tgt_i.inst;

    -- A sequential pc on the upper half : the previous instruction was a
    -- compressed one in the low half of this word, or a 32-bit one that
    -- ended in its low half : this word was read last, its upper half is in
    -- half_r
    -- (in S_FETCH_DECODE the pc and the sequence flag are written : pc_i
    -- and seq_i, registers, instead of addr_i and seq_req_i)
    hit_req   <= seq_req_i and addr_i(1);
    hit       <= seq_i and pc_i(1);
    half      <= half_r             when hit     = '1' else
                 word(31 downto 16) when pc_i(1) = '1' else
                 word(15 downto  0);
    half_is_c <= '0' when half(1 downto 0) = "11" else '1';

    -- Second read : after the first one (second_r), or at once when the first
    -- half is in half_r (in S_FETCH_DECODE : the pc is written)
    second    <= second_r or (fetch_i and hit and not half_is_c);

    -- Aligned requests. No request in the cycle of the answer (it ends the
    -- request : the next one starts after it), nor when the instruction is in
    -- half_r
    imem_ini_o.addr  <= word_next_i & "00" when second = '1' else
                        addr_i(31 downto 2) & "00";
    imem_ini_o.valid <= imem_valid_i and not imem_tgt_i.ready and (second or not hit_req);

    -- The instruction arrives (in S_FETCH_DECODE) : the second word, or the
    -- first half (from half_r or read) when it is a compressed instruction or
    -- the low half of a 32-bit one
    ready     <= fetch_i and imem_tgt_i.ready when second_r = '1' else
                 fetch_i and (hit or imem_tgt_i.ready) and (half_is_c or not pc_i(1));
    inst_we   <= ready;
    inst      <= word(15 downto 0) & half_r when second_r  = '1' else
                 expand_c(half)             when half_is_c = '1' else
                 word;

    process(clk_i, arst_b_i)
    begin
      if arst_b_i = '0' then
        half_r       <= (others => '0');
        second_r     <= '0';
        compressed_r <= '0';
      elsif rising_edge(clk_i) then
        -- Each word read
        if fetch_i = '1' and imem_tgt_i.ready = '1' then
          half_r <= word(31 downto 16);
        end if;
        -- A 32-bit instruction on the upper half : its low half is in
        -- half_r, the next word gives its high half
        if ready = '1' then
          second_r <= '0';
        elsif second = '1' then
          second_r <= '1';
        elsif fetch_i = '1' and imem_tgt_i.ready = '1' and pc_i(1) = '1' then
          second_r <= '1';
        end if;
        if ready = '1' then
          compressed_r <= half_is_c and not second_r;
        end if;
      end if;
    end process;

    compressed_o    <= compressed_r;
    compressed_in_o <= half_is_c and not second_r;
  end generate gen_c;

end architecture behavioural;
