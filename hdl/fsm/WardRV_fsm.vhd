-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : WardRV_fsm.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: 
-- This module implements the main control logic for the WardRV processor.
-- It uses a multi-cycle Finite State Machine (FSM) to minimize area : one
-- ALU (WardRV_fsm_alu), used in every state from registers. With ALU_WIDTH =
-- 32 :
--   S_FETCH_DECODE : the instruction arrives, it is decoded (registered
--                    decoder), rs1 (alu_res_r) and rs2 (rs2_r) are read ; the
--                    ALU computes pc + 4 (pc + 2) in pc_seq_next_r
--   S_PC_SEQ       : ALU_WIDTH = 8 : the other slices of pc + 4 (the ALU
--                    computes one slice per cycle, the first one when the
--                    instruction arrives) ; with one read port, rs2 is read
--                    there
--   S_RS2          : RF_READ_PORTS = 1 (ALU_WIDTH = 32) : rs2 is read in rs2_r
--   S_CSR          : CSR instruction, MRET (rare) : the CSR is read in rs2_r
--                    (these instructions do not read rs2), from the
--                    registered decoder
--   S_EXECUTE      : the ALU computes the result (value, load / store
--                    address, jump target, comparison of a branch) ; a
--                    multiplication / division (ZMMUL, M) is computed by
--                    WardRV_fsm_muldiv, one bit per ALU operation
--   S_BRANCH       : branch, taken or not : the ALU computes the target (the
--                    next state of S_EXECUTE does not wait for the
--                    comparison, kept in branch_taken_r)
--   S_MEMORY       : loads / stores
--   S_WRITEBACK    : one cycle, without the ALU : register file, next pc
--                    and request of the next instruction, from registers
--   S_TRAP (interrupt or exception : illegal instruction, misaligned
--   address, environment call, breakpoint) and S_DEBUG (debug mode entry /
--   exit) are rare.
-- With ALU_WIDTH = 8 the ALU needs one cycle per slice : S_EXECUTE and
-- S_BRANCH last four cycles, pc + 4 takes the arrival of the instruction and
-- S_PC_SEQ (three cycles).
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-02-01  1.0      mrosiere Created
-- 2026-04-06  1.1      mrosiere Move decode into specific module
--                               Add instruction type to report
-- 2026-11-17  1.2      mrosiere MRET effect only in WRITEBACK
-- 2026-11-17  1.3      mrosiere Debug hooks (WardRV_fsm_debug, WardRV_fsm_debug_bus)
-- 2026-11-20  1.4      mrosiere trap_mtval removed (mtval read-only zero)
-- 2026-11-20  1.5      mrosiere ALU source B : one immediate from the decoder
-- 2026-12-17  1.6      mrosiere Generics RV32E, ZICSR
-- 2026-12-18  1.7      mrosiere pc_is_seq_r removed : the ALU computes pc + 4 in
--                               S_WRITEBACK (was S_FETCH, kept in pc_is_seq_r)
-- 2026-12-18  1.8      mrosiere Register file with one read port : rs1 read in
--                               S_DECODE into alu_res_r ; branch : comparison in
--                               S_EXECUTE, target in S_BRANCH_DECISION
-- 2026-12-18  1.9      mrosiere Generic SHIFT_STEP : bits shifted per cycle
-- 2026-12-18  1.10     mrosiere Generic ALU_WIDTH : the ALU computes one slice
--                               per cycle, S_EXECUTE, S_BRANCH_DECISION and
--                               S_WRITEBACK last one cycle per slice
-- 2026-12-18  1.11     mrosiere ALU_WIDTH = 8 : data accesses of one byte per
--                               request ; ALU_WIDTH 8 or 32 only
-- 2026-12-19  1.12     mrosiere S_BRANCH_DECISION removed : the target of a
--                               taken branch is computed in S_WRITEBACK
--                               (instead of pc + 4, not needed)
-- 2026-12-19  1.13     mrosiere The instruction request goes out in the cycle
--                               that writes the pc (S_WRITEBACK, S_TRAP) :
--                               S_FETCH lasts one cycle less ; S_DEBUG after a
--                               debug mode entry / exit
-- 2026-12-19  1.14     mrosiere S_FETCH and S_DECODE merged into
--                               S_FETCH_DECODE : rs1 is read when the
--                               instruction arrives (synchronous instruction
--                               memory)
-- 2026-12-19  1.15     mrosiere Multi-cycle ALU : slices and passes of a shift
--                               in WardRV_fsm_alu (alu_done, alu_be)
--                               Review : constants aligned, trap causes in
--                               RV_pkg, rs1 of the instruction that arrives
--                               from WardRV_fsm_fetch (no imem_tgt in
--                               WardRV_fsm), default values first in the ALU
--                               control, debug mode entry in each state
-- 2026-12-19  1.16     mrosiere Comments (contract of the ALU sources,
--                               alu_addr), alu_slice_en ; simulation checks
--                               (dbg_pc_we, source A of a shift) ; unused
--                               signals removed
-- 2026-12-19  1.17     mrosiere ECALL : environment call exception (S_EXECUTE
--                               -> S_TRAP, mepc = pc of the ECALL) ; machine
--                               timer interrupt (mtip_i, after the external one)
-- 2026-12-19  1.18     mrosiere Exceptions of S_EXECUTE : illegal instruction
--                               (encoding, CSR address, write of a read-only
--                               CSR, DRET out of the debug mode), misaligned
--                               jump / taken branch target, load, store ; cause
--                               kept in exc_code_r for S_TRAP
-- 2026-12-20  1.19     mrosiere Generic ZMMUL : multiplications by
--                               WardRV_fsm_muldiv in S_EXECUTE (34 cycles,
--                               the ALU waits)
-- 2026-12-20  1.20     mrosiere Generic M : divisions by WardRV_fsm_muldiv,
--                               misa.M
-- 2026-12-20  1.21     mrosiere WardRV_fsm_muldiv drives the ALU (operation,
--                               sources) : no adder of its own ; ALU_RSUB
-- 2026-12-20  1.22     mrosiere Debug mode : an instruction that would raise
--                               an exception is a NOP (no register, CSR nor
--                               memory write : exc_r in S_WRITEBACK)
-- 2026-12-20  1.23     mrosiere Load data written in alu_res_r at the end of
--                               S_MEMORY (no data register in
--                               WardRV_fsm_memory with word accesses)
-- 2026-12-20  1.24     mrosiere MRET : mepc through the ALU, jump target (no
--                               csr_rdata leg in the next pc multiplexer)
-- 2026-12-20  1.25     mrosiere Load / store trigger : not on an illegal
--                               instruction (priv spec 3.1.15)
-- 2026-12-20  1.26     mrosiere Exception in debug mode : the debug unit sends
--                               the core to the exception entry of the ROM
--                               (cmderr 3) instead of a NOP : S_EXECUTE ->
--                               S_DEBUG, pc written in S_DEBUG
-- 2026-12-21  1.27     mrosiere Generic C : compressed instructions (Zca),
--                               expanded by WardRV_fsm_fetch ; pc + 2 after a
--                               compressed instruction, no misaligned
--                               instruction address (IALIGN = 16)
--                               debug_o : instruction retired, for the counters
--                               of a testbench
-- 2026-12-21  1.28     mrosiere Maximum frequency : S_EXECUTE no longer decides
--                               the trap of an exception (exc_r, taken in
--                               S_MEMORY or S_WRITEBACK, which write nothing)
--                               and the data request follows the decoder alone
--                               (dmem_kill : no request on the bus after an
--                               exception) ; same cycles without exception
-- 2026-12-21  1.29     mrosiere Generic RF_READ_PORTS : rs2 in the register
--                               rs2_r, read with rs1 when the instruction
--                               arrives (2 read ports) or in S_RS2 (1 port) :
--                               S_EXECUTE starts from registers ; decoder with
--                               registered outputs (the instruction that arrives
--                               is decoded in S_FETCH_DECODE) ; CSR read in
--                               S_FETCH_DECODE (value in rs2_r : a CSR
--                               instruction does not read rs2, csr_valid_r) ;
--                               branch equality from the operand registers
--                               (ALU_WIDTH = 32)
-- 2026-12-21  1.30     mrosiere ALU_WIDTH = 32 : pc + 4 (pc + 2) computed by the
--                               ALU in S_FETCH_DECODE (pc_seq_next_r), target of
--                               a taken branch in S_BRANCH : S_WRITEBACK does
--                               not use the ALU (one cycle) ; branch equality
--                               from the ALU (equal_o : a xor b) ; the sequence
--                               flags of C renamed pc_is_seq_next, pc_is_seq_r
--                               ALU_WIDTH = 8 : pc + 4 slice by slice from the
--                               arrival of the instruction to S_PC_SEQ (rs2 read
--                               there with one read port) : S_WRITEBACK does
--                               not use the ALU with any ALU_WIDTH
--                               Branch : the decoder gives the operation of
--                               S_EXECUTE (no override) ; a taken branch to a
--                               misaligned target traps from S_BRANCH (imm(1))
--                               ALU_WIDTH = 8, one read port : rs2 read in
--                               S_PC_SEQ only by the instructions that read it
--                               ALU_WIDTH = 32 : misaligned address / target
--                               from bits 1..0 of the sum (alu_sum_low), not of
--                               the result of the ALU
-- 2026-12-21  1.31     mrosiere alu_res_r : the values that do not come from the
--                               ALU selected apart (alu_res_r_other, attribute
--                               keep), then the result of the ALU, which arrives
--                               last
-- 2026-12-21  1.32     mrosiere S_CSR : a CSR instruction or MRET reads its CSR
--                               in a cycle of its own, from the registered
--                               decoder (was when the instruction arrives)
-- 2026-12-21  1.33     mrosiere ALU controls straight from the registers of the
--                               decoder, which hold the controls of the cycle
--                               (pc + 4, instruction, target of a branch) : no
--                               multiplexer by the state in front of the adder
-- 2026-12-21  1.34     mrosiere SLT, SLTU, SLTI, SLTIU : the comparison of a
--                               branch, its result (branch_taken_r) written to
--                               rd : the carry does not cross the result
--                               multiplexer of the ALU, no special case with
--                               ALU_WIDTH = 8
-- 2026-12-21  1.35     mrosiere The shifter of the ALU reads alu_res_r (rs1, then
--                               the result of the previous pass), not the
--                               source A behind its multiplexer
-- 2026-12-21  1.36     mrosiere A branch always goes through S_BRANCH (was a
--                               taken branch only) : the next state of S_EXECUTE
--                               does not depend on the carry of the ALU ; one
--                               cycle more for a branch that is not taken
-- 2026-12-21  1.37     mrosiere C : pc + 2 without the adder (same word : bit 1
--                               set ; next word : pc + 4 with bit 1 cleared) :
--                               the ALU always adds 4, the flag of the
--                               compressed instruction selects after the adder
-- 2026-12-21  1.38     mrosiere One comparison flag from the ALU (alu_carry :
--                               signed when the decoder asks for it,
--                               cmp_signed_i) : a branch or SLT / SLTU is
--                               decided right after the carry
-- 2026-12-21  1.39     mrosiere ALU controls of pc + 4 loaded from the state
--                               alone (S_RESET, S_WRITEBACK, S_TRAP, S_DEBUG)
-- 2026-12-21  1.40     mrosiere Inversions of the sources of the ALU from the
--                               decoder (alu_inv_a, alu_inv_b) : CSRRC / CSRRCI
--                               is ALU_AND with the source A inverted
-- 2026-12-22  1.41     mrosiere Area : the address of the CSR and zimm are in
--                               the immediate register of the decoder (no
--                               register of their own) ; zimm is loaded in
--                               alu_res_r in S_CSR (the operand, as rs1 : no
--                               leg in the source A multiplexer) ; CSRRW /
--                               CSRRWI : no ALU operation, the new value is
--                               the operand in alu_res_r ; no register of the
--                               address of rs2 with two read ports
-- 2026-12-22  1.42     mrosiere C, ALU_WIDTH = 32 : the address of the second
--                               read of an instruction across two words is
--                               pc + 4 of the ALU (no incrementer in
--                               WardRV_fsm_fetch)
-- 2026-12-22  1.43     mrosiere Multiplication / division : the ALU controls of
--                               each operation come from the registers of the
--                               decoder (no override in front of the adder)
-- 2026-12-22  1.44     mrosiere Maximum frequency with the debug unit : the
--                               address of the instruction request does not
--                               depend on the debug mode entry decided in the
--                               cycle (no request then) ; address of the
--                               triggers from the sum of the ALU
-- 2026-12-22  1.45     mrosiere Load / store triggers evaluated in the first
--                               cycle of S_MEMORY, on the address in alu_res_r
--                               (was at the end of S_EXECUTE, behind the ALU) :
--                               the request stays off the data bus (trig_kill),
--                               the access is not made, no cycle more
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.logic_pkg.all;
use     asylum.WardRV_pkg.all;
use     asylum.RV_pkg.all;
use     asylum.WardRV_stats_pkg.all;
use     asylum.WardRV_decode_pkg.all;
use     asylum.WardRV_fsm_alu_pkg.all;
use     asylum.WardRV_debug_pkg.all;

entity WardRV_fsm is
  generic (
  --VENDORID             : std_logic_vector(31 downto 0) := (others => '0');
    HARTID               : std_logic_vector(31 downto 0) := (others => '0');       -- mhartid : hart number
    RESET_ADDR           : std_logic_vector(31 downto 0) := (others => '0');       -- pc after reset
    RV32E                : boolean                       := false;                 -- RV32E base (16 registers) instead of RV32I
    ZICSR                : boolean                       := true;                  -- Zicsr : CSRs, interrupt (needed by the debug options)
    ZMMUL                : boolean                       := false;                 -- Zmmul : MUL, MULH, MULHSU, MULHU (multi-cycle)
    M                    : boolean                       := false;                 -- M : Zmmul and DIV, DIVU, REM, REMU (multi-cycle)
    C                    : boolean                       := false;                 -- C (Zca) : compressed instructions (16 bits)
    ALU_WIDTH            : positive                      := 32;                    -- Bits computed by the ALU per cycle (8 or 32)
    SHIFT_STEP           : positive                      := 32;                    -- Largest shift of a pass of the ALU (1, 2, 4, 8, 16 or 32), limited to ALU_WIDTH
    RF_READ_PORTS        : positive                      := 2;                     -- Register file read ports : 2 (rs1 and rs2 when the instruction arrives) or 1 (rs2 in S_RS2 : one cycle more)
    VERBOSE              : boolean                       := true;                  -- Simulation : one report line per instruction

    -- Debug (RISC-V Debug Spec 1.0, see WardRV_fsm_debug)
    DEBUG_ENABLE         : boolean                       := false;                 -- Debug mode, for the Debug Module WardRV_dbg_dm
    NB_TRIGGERS          : natural                       := 0;                     -- Hardware breakpoints / watchpoints (needs DEBUG_ENABLE)
    EBREAK_EXCEPTION     : boolean                       := false;                 -- EBREAK raises a breakpoint exception
    RESETHALTREQ_ENABLE  : boolean                       := false;                 -- Halt before the first instruction on request
    TRIGGER_RANGE_ENABLE : boolean                       := false                  -- Triggers : match >= / < and chain (address ranges)
  );
  port (
    clk_i                : in  std_logic;                                          -- Clock
    arst_b_i             : in  std_logic;                                          -- Asynchronous reset, active low

    -- Instruction Interface
    imem_ini_o           : out imem_ini_t;                                         -- Instruction request (pc)
    imem_tgt_i           : in  imem_tgt_t;                                         -- Instruction (synchronous memory : one cycle after the request)

    -- Data Interface
    dmem_ini_o           : out dmem_ini_t;                                         -- Load / store request
    dmem_tgt_i           : in  dmem_tgt_t;                                         -- Load data, ready

    -- Interruption Interface
    meip_i               : in  std_logic;                                          -- Machine external interrupt pending
    mtip_i               : in  std_logic                     := '0';               -- Machine timer interrupt pending (mtime >= mtimecmp, timer outside the core)

    -- Information for a testbench (performance counters, trace : see
    -- wardrv_debug_t), no logic when unconnected
    debug_o              : out wardrv_debug_t;

    -- Debug Interface (DEBUG_ENABLE) : to / from WardRV_dbg_dm
    dbg_hart_req_i       : in  dbg_hart_req_t                := DBG_HART_REQ_NULL; -- Halt / resume requests
    dbg_mem_ini_o        : out dmem_ini_t;                                         -- Debug memory request (debug mode)
    dbg_mem_tgt_i        : in  dmem_tgt_t                    := DMEM_TGT_NULL      -- Debug memory data, ready
  );
end entity WardRV_fsm;

architecture behavioural of WardRV_fsm is
  constant C_IMM_4   : std_logic_vector(31 downto 0) := (2 => '1', others => '0');
  -- Bits of an instruction address : IALIGN = 32 (bits 1..0 = 0), with C
  -- IALIGN = 16 (bit 0 = 0)
  constant PC_MASK   : std_logic_vector(31 downto 0) := mux2(C, x"FFFFFFFE", x"FFFFFFFC");

  -- ALU slices : ALU_WIDTH bits per cycle (see WardRV_fsm_alu)
  constant NB_SLICES : positive                      := 32 / ALU_WIDTH;
  subtype  slice_t   is std_logic_vector(ALU_WIDTH-1 downto 0);

  -- v with its high slice replaced by top : the result of an operation that
  -- computes the low slice first (ALU_ADD : load / store address, next pc),
  -- in the cycle of its last slice (the other slices are already in v). Not
  -- for SRL / SRA (high slice first).
  function with_top(v : std_logic_vector(31 downto 0); top : slice_t) return std_logic_vector is
    variable r : std_logic_vector(31 downto 0) := v;
  begin
    r(31 downto 32-ALU_WIDTH) := top;
    return r;
  end function;

  -- FSM states representing the standard RISC-V instruction cycle phases.
  -- This multi-cycle design explicitly separates these phases into distinct states.
  type state_t is (S_RESET,
                   S_FETCH_DECODE,
                   S_PC_SEQ,
                   S_RS2,
                   S_CSR,
                   S_EXECUTE,
                   S_BRANCH,
                   S_MEMORY, 
                   S_WRITEBACK,
                   S_TRAP,
                   S_DEBUG);
                   
  signal state_r                    : state_t;
  signal state_r_next               : state_t;

  signal state_is_reset             : std_logic;
  signal state_is_fetch_decode      : std_logic;
  signal state_is_rs2               : std_logic;
  signal state_is_csr               : std_logic;
  signal state_is_debug             : std_logic;
  signal state_is_branch            : std_logic;
  signal state_is_pc_seq            : std_logic;
  signal inst_ready                 : std_logic; -- S_FETCH_DECODE, the instruction arrives
  signal state_is_execute           : std_logic;
  signal state_is_memory            : std_logic;
  signal state_is_writeback         : std_logic;
  signal state_is_trap              : std_logic;

  -- CPU State
  signal pc_r_next                  : std_logic_vector(31 downto 0);
  signal pc_r_we                    : std_logic;
  signal pc_r                       : std_logic_vector(31 downto 0);

  signal branch_taken               : std_logic;
  signal branch_taken_r_we          : std_logic;
  signal branch_taken_r             : std_logic;

  -- Current Instruction (WardRV_fsm_fetch : instruction register, rs1 of the
  -- instruction that arrives)
  signal inst                       : std_logic_vector(31 downto 0);
  signal inst_compressed            : std_logic; -- C : the instruction is a compressed one (pc + 2)
  signal pc_seq_compressed          : std_logic; -- C : pc + 2 (the instruction is a compressed one)
  signal pc_seq_same_word           : std_logic; -- C : pc + 2 is in the word of the pc
  signal pc_seq_next_r              : std_logic_vector(31 downto 0); -- pc + 4 (pc + 2), computed in S_FETCH_DECODE (ALU_WIDTH = 8 : and S_PC_SEQ)
  signal fetch_compressed_in        : std_logic;                     -- C : the instruction that arrives is a compressed one
  signal pc_is_seq_next             : std_logic; -- C : the next pc follows the instruction (S_WRITEBACK : pc + 2 / pc + 4)
  signal pc_is_seq_r                : std_logic;
  signal fetch_seq                  : std_logic; -- C : the instruction requested follows the previous one (in the cycle of the request)
  signal fetch_word_next            : std_logic_vector(31 downto 2); -- C : the word after the one of the pc (second read of an instruction across two words)
  signal fetch_rs1_re               : std_logic;
  signal fetch_rs1_addr             : std_logic_vector(4 downto 0);
  signal fetch_rs2_re               : std_logic;
  signal fetch_rs2_addr             : std_logic_vector(4 downto 0);
  signal fetch_inst_in              : std_logic_vector(31 downto 0); -- The instruction that arrives (decoded in S_FETCH_DECODE)

  signal imem_ini                   : imem_ini_t;
  signal imem_tgt                   : imem_tgt_t;
  signal imem_valid                 : std_logic;
  signal imem_addr                  : std_logic_vector(31 downto 0);
  signal imem_ready                 : std_logic;
  signal imem_rdata                 : std_logic_vector(31 downto 0);

  -- Internal
  signal dmem_valid                 : std_logic;
  signal dmem_kill                  : std_logic; -- The request of the last cycle of S_EXECUTE does not go on the bus (exception, debug)
  signal dmem_ready                 : std_logic;
  signal dmem_rdata                 : std_logic_vector(31 downto 0); -- Load data (S_MEMORY, with dmem_ready)
  signal dmem_ini                   : dmem_ini_t;
  signal dmem_tgt                   : dmem_tgt_t;

  -- Intermediate register for ALU result to be used across FSM cycles.
  signal alu_res_r_we               : std_logic;
  signal alu_res_r                  : std_logic_vector(31 downto 0);
  signal alu_res_r_other            : std_logic_vector(31 downto 0); -- Value of alu_res_r that is not the result of the ALU
  signal alu_res_r_other_sel        : std_logic;
  attribute keep                    : boolean;
  attribute keep of alu_res_r_other : signal is true;
  signal alu_addr                   : std_logic_vector(31 downto 0); -- Load / store address (ALU_ADD), in the last cycle of S_EXECUTE
  signal trig_mem_first_r           : std_logic; -- The previous cycle was the last one of S_EXECUTE
  signal trig_kill                  : std_logic; -- A load / store trigger fires : the request stays off the data bus
  signal trig_mem_first             : std_logic; -- First cycle of S_MEMORY : the load / store triggers are evaluated (address in alu_res_r)
  signal alu_sum                    : slice_t;                       -- The sum of the slice, before the result multiplexer of the ALU
  signal alu_sum_low                : std_logic_vector(1 downto 0);  -- Bits 1..0 of the sum (slice 0 with ALU_WIDTH = 32)
  signal addr_lo                    : std_logic_vector(1 downto 0);  -- Bits 1..0 of a load / store address, of a jump target

  signal execute_done               : std_logic; -- The operation of S_EXECUTE ends : alu_done, or muldiv_done (multiplication)
  signal execute_last               : std_logic; -- Last cycle of S_EXECUTE
  signal writeback_last             : std_logic; -- Last cycle of S_WRITEBACK : the effects of the instruction

  -- ALU operation and flag signals. These control the ALU's function and capture its status.
  signal alu_src_a                  : std_logic_vector(31 downto 0);
  signal alu_src_b                  : std_logic_vector(31 downto 0);
  signal alu_op                     : alu_op_t;
  signal alu_run                    : std_logic;  -- The ALU computes over several cycles (slices, passes of a shift)
  signal alu_res                    : slice_t;    -- One slice of the result
  signal alu_slice_en               : std_logic_vector(NB_SLICES-1 downto 0); -- Slice of alu_res (one bit per slice, one-hot)
  signal alu_done                   : std_logic;  -- Last cycle of the operation
  signal alu_carry                  : std_logic;
  signal alu_equal                  : std_logic;

  -- Multiplication / division (ZMMUL, M, WardRV_fsm_muldiv) : in S_EXECUTE,
  -- with the ALU
  signal muldiv_run                 : std_logic;
  signal muldiv_alu_load            : std_logic;                     -- The decoder loads the ALU controls of its next operation :
  signal muldiv_alu_inv_a           : std_logic;                     --   a sum, with the source A inverted
  signal muldiv_alu_inv_b           : std_logic;                     --   or the source B inverted
  signal muldiv_alu_a_lo            : std_logic;                     --   source A : alu_res_r (ALU_SRC_A_RS1), else muldiv_src_a
  signal muldiv_alu_b_rs2           : std_logic;                     --   source B : rs2, else the immediate (0 for an R-type)
  signal muldiv_src_a               : std_logic_vector(31 downto 0); -- Source A ALU_SRC_A_MULDIV
  signal muldiv_lo_keep             : std_logic;                     -- alu_res_r kept
  signal muldiv_lo_we               : std_logic;                     -- alu_res_r <= muldiv_lo
  signal muldiv_lo                  : std_logic_vector(31 downto 0);
  signal muldiv_q_we                : std_logic;                     -- Division : alu_res_r(0) <= muldiv_q (bit of the quotient)
  signal muldiv_q                   : std_logic;
  signal muldiv_done                : std_logic;

  -- Control signals decoded from the current instruction
  signal dec_imm_i                  : std_logic_vector(31 downto 0);
  signal dec_imm_s                  : std_logic_vector(31 downto 0);
  signal dec_imm_b                  : std_logic_vector(31 downto 0);
  signal dec_imm_u                  : std_logic_vector(31 downto 0);
  signal dec_imm_j                  : std_logic_vector(31 downto 0);
  signal dec_imm                    : std_logic_vector(31 downto 0);
  signal dec_rd_addr                : std_logic_vector(4 downto 0);
  signal dec_rs1_addr               : std_logic_vector(4 downto 0);
  signal dec_rs2_addr               : std_logic_vector(4 downto 0);
  signal dec_rd_we                  : std_logic;
  signal dec_rd_src                 : rd_src_t;
  signal dec_rs2_re                 : std_logic;
  signal dec_alu_op                 : alu_op_t;
  signal dec_alu_src_a_sel          : alu_src_a_sel_t;
  signal dec_alu_src_b_sel          : alu_src_b_sel_t;
  signal dec_alu_inv_a              : std_logic; -- Source A of the ALU inverted
  signal dec_alu_inv_b              : std_logic; -- Source B of the ALU inverted
  signal dec_alu_pc_seq             : std_logic; -- The decoder loads the ALU controls of pc + 4
  signal dec_alu_branch             : std_logic; -- The decoder loads the ALU controls of the target of a branch
  signal alu_inv_a                  : std_logic;
  signal alu_inv_b                  : std_logic;
  signal dec_muldiv                 : std_logic;
  signal dec_muldiv_op              : std_logic_vector(2 downto 0);
  signal dec_dmem_req               : std_logic;
  signal dec_dmem_we                : std_logic;
  signal dec_dmem_be                : std_logic_vector(3 downto 0);
  signal dec_dmem_data_unsigned     : std_logic;
  signal dec_is_branch              : std_logic;
  signal dec_branch_use_flag_equal  : std_logic;
  signal dec_branch_use_flag_carry  : std_logic;
  signal dec_branch_use_flag_sign   : std_logic;
  signal dec_branch_flag_is_set     : std_logic;
  signal dec_pc_sel                 : std_logic_vector(1 downto 0);
  signal dec_csr_we                 : std_logic;
  signal dec_csr_re                 : std_logic;
  signal csr_addr                   : std_logic_vector(11 downto 0); -- CSR units : read in S_CSR, write in S_WRITEBACK
  signal csr_zimm                   : std_logic_vector(31 downto 0); -- CSRRWI / CSRRSI / CSRRCI : immediate (loaded in alu_res_r in S_CSR)
  signal dec_csr_imm                : std_logic;                     -- The operand of the CSR instruction is zimm
  signal dec_alu_res_we             : std_logic;                     -- S_EXECUTE writes the result of the ALU in alu_res_r
  signal dec_csr_access_in          : std_logic;                     -- The instruction that arrives reads or writes a CSR (S_CSR)
  signal csr_valid_r                : std_logic;                     -- The CSR of the instruction exists (read in S_CSR)
  signal dec_inst_type              : inst_type_t;
  signal dec_inst_is_mret           : std_logic;
  signal dec_inst_is_ecall          : std_logic;
  signal dec_inst_is_ebreak         : std_logic;
  signal dec_inst_is_dret           : std_logic;
  signal dec_illegal                : std_logic;
  signal inst_is_mret               : std_logic;
     
  -- CSR Signals
  signal csr_we                     : std_logic; -- Write enable for CSRs

  signal csr_rdata                  : std_logic_vector(31 downto 0);
  signal csr_rdata_core             : std_logic_vector(31 downto 0);
  signal csr_valid_core             : std_logic; -- The CSR address is a machine mode CSR
  signal csr_mtvec                  : std_logic_vector(31 downto 0);  

  -- Trap
  signal trap_valid                 : std_logic;
  signal trap                       : std_logic;
  signal trap_mirq                  : std_logic;
  signal trap_irq_timer             : std_logic; -- The interrupt taken is the timer one

  -- Exceptions (last cycle of S_EXECUTE), cause kept for S_TRAP
  signal csr_access                 : std_logic;
  signal is_jump                    : std_logic;
  signal mem_misaligned             : std_logic;
  signal exc_illegal                : std_logic;
  signal exc_ecall                  : std_logic;
  signal exc_inst_misaligned        : std_logic;
  signal exc_branch_misaligned      : std_logic; -- S_EXECUTE : taken branch to a misaligned target (debug mode ; else trap from S_BRANCH)
  signal exc_load_misaligned        : std_logic;
  signal exc_store_misaligned       : std_logic;
  signal exc_any                    : std_logic; -- S_EXECUTE : exception condition of the instruction
  signal exc                        : std_logic;
  signal dbg_exc                    : std_logic; -- S_EXECUTE : exception in debug mode (S_DEBUG, exception entry of the ROM)
  signal exc_code                   : std_logic_vector(3 downto 0);
  signal exc_r                      : std_logic; -- S_TRAP : the trap is an exception of S_EXECUTE
  signal trig_mem_req               : std_logic; -- Load / store seen by the triggers
  signal exc_code_r                 : std_logic_vector(3 downto 0);
  signal trap_cause                 : std_logic_vector(31 downto 0);
  signal trap_pc                    : std_logic_vector(31 downto 0);

  -- Mux selection signals for ALU inputs, determined by the FSM state or decoder.
  signal alu_src_a_sel              : alu_src_a_sel_t;
  signal alu_src_b_sel              : alu_src_b_sel_t;
  signal rs_re                      : std_logic;                     -- Register file, read port 1
  signal rs_addr                    : std_logic_vector(4 downto 0);
  signal rs_val                     : std_logic_vector(31 downto 0); -- rs1 in S_FETCH_DECODE, rs2 in S_RS2 (one read port)
  signal rs2_val                    : std_logic_vector(31 downto 0); -- Read port 2 : rs2 in S_FETCH_DECODE (two read ports)
  signal rs2_r                      : std_logic_vector(31 downto 0); -- rs2 of the instruction (source B of the ALU, store data), or the value of its CSR
  -- synthesis translate_off
  signal rs1_report_r               : std_logic_vector(31 downto 0); -- Simulation trace only
  signal pc_report_r                : std_logic_vector(31 downto 0); -- Simulation trace only
  signal addr_report_r              : std_logic_vector(31 downto 0); -- Simulation trace only (alu_res_r gets the load data)
  -- synthesis translate_on
  signal regfile_rd_we              : std_logic; -- Combined RF write enable
  signal regfile_rd_wdata           : std_logic_vector(31 downto 0); -- Data to write back

  -- Next PC of the instruction (without debug)
  signal pc_next                    : std_logic_vector(31 downto 0);
  signal pc_link                    : std_logic_vector(31 downto 0); -- Link of JAL / JALR : pc + 4 (pc + 2)

  -- Debug
  signal dbg_debug_mode             : std_logic; -- Hart in debug mode
  signal dbg_irq_mask               : std_logic; -- Interrupts masked
  signal dbg_exception              : std_logic; -- EXECUTE : breakpoint exception
  signal dbg_trap_bkpt              : std_logic; -- TRAP    : the trap is a breakpoint
  signal dbg_pc_we                  : std_logic; -- pc <= dbg_pc : debug mode entry / exit
  signal dbg_pc_reenter             : std_logic; -- dbg_pc_we in S_DEBUG (exception in debug mode) : a register
  signal dbg_pc                     : std_logic_vector(31 downto 0);
  signal dbg_csr_rdata              : std_logic_vector(31 downto 0);
  signal dbg_csr_valid              : std_logic; -- The CSR address is a CSR of the debug unit

begin

  --------------------------------------------------------------------
  -- Instruction Fetch Module
  -- Encapsulates the complexity of the instruction bus handshake.
  --------------------------------------------------------------------
  inst_fetch : entity asylum.WardRV_fsm_fetch
  generic map (
    ZICSR        => ZICSR,
    C            => C
  )
  port map (
    clk_i        => clk_i,
    arst_b_i     => arst_b_i,
    
    -- Control/Status
    imem_valid_i => imem_valid,
    addr_i       => imem_addr,
    fetch_i      => state_is_fetch_decode,
    pc_i         => pc_r,
    word_next_i  => fetch_word_next,
    seq_req_i    => fetch_seq,
    seq_i        => pc_is_seq_r,
    imem_ready_o => imem_ready,
    inst_o       => inst,
    compressed_o => inst_compressed,
    compressed_in_o => fetch_compressed_in,
    rs1_re_o     => fetch_rs1_re,
    rs1_addr_o   => fetch_rs1_addr,
    rs2_re_o     => fetch_rs2_re,
    rs2_addr_o   => fetch_rs2_addr,
    inst_in_o    => fetch_inst_in,

    -- Physical Interface
    imem_ini_o   => imem_ini,
    imem_tgt_i   => imem_tgt
  );

  -- The request (imem_valid, FSM process) goes out in the cycle before
  -- S_FETCH_DECODE, at the address that the pc gets at the end of this cycle
  -- (S_WRITEBACK : next pc, S_TRAP : mtvec), and is held in S_FETCH_DECODE
  -- until the instruction is ready. The instruction memory is synchronous
  -- (the instruction comes one cycle after the request at the earliest) :
  -- rs1 is read from the instruction that arrives (fetch_rs1_*, bypass of
  -- the instruction register in WardRV_fsm_fetch). A debug mode entry / exit
  -- changes the pc and the debug mode at once : the request waits for
  -- S_DEBUG (the debug mode selects the memory).
  -- (the address does not depend on the debug mode entry / exit decided in
  -- this cycle, dbg_pc_we : no request then ; in S_DEBUG after an exception
  -- in debug mode, dbg_pc_we comes from a register)
  imem_addr  <= dbg_pc  when DEBUG_ENABLE and dbg_pc_reenter = '1'                    else
                pc_next when writeback_last = '1' or state_is_trap = '1'              else
                pc_r;
  imem_rdata <= inst;
  inst_ready <= state_is_fetch_decode and imem_ready;  -- The instruction arrives

  -- C : the fetch unit keeps the upper half of the last word read. The next
  -- pc of S_WRITEBACK (pc + 2, pc + 4 : no jump, no taken branch, no debug
  -- mode entry) follows the instruction : on an upper half, it is in the
  -- last word read. A trap or a debug mode entry / exit writes the pc again
  -- (pc_is_seq_r <= 0).
  pc_is_seq_next <= state_is_writeback and not is_jump and not (dec_is_branch and branch_taken_r) and not dbg_pc_we;

  -- C : a 32-bit instruction that starts on an upper half (pc(1) = 1) needs
  -- the word after the one of the pc : bits 31..2 of pc + 4, the sum that the
  -- ALU computes during S_FETCH_DECODE (no adder in the fetch unit). With
  -- slices the ALU gives one slice per cycle : an incrementer.
  gen_fetch_word_next : if NB_SLICES = 1
  generate
    fetch_word_next <= alu_res(31 downto 2);
  end generate gen_fetch_word_next;

  gen_fetch_word_next_slices : if NB_SLICES > 1
  generate
    fetch_word_next <= std_logic_vector(unsigned(pc_r(31 downto 2)) + 1);
  end generate gen_fetch_word_next_slices;
  fetch_seq   <= pc_is_seq_next when pc_r_we = '1' else pc_is_seq_r;
  
  --------------------------------------------------------------------
  -- Decoder Instance
  -- It interprets the instruction that arrives (S_FETCH_DECODE) and keeps
  -- its control signals and immediate values in registers until the next
  -- instruction : S_EXECUTE starts from registers.
  --------------------------------------------------------------------
  inst_decode : entity asylum.WardRV_fsm_decode
  generic map (
    ZICSR                    => ZICSR,
    ZMMUL                    => ZMMUL,
    M                        => M
  )
  port map (
    clk_i                    => clk_i,
    arst_b_i                 => arst_b_i,
    load_i                   => inst_ready,
    inst_i                   => fetch_inst_in,
    imm_i_o                  => dec_imm_i,
    imm_s_o                  => dec_imm_s,
    imm_b_o                  => dec_imm_b,
    imm_u_o                  => dec_imm_u,
    imm_j_o                  => dec_imm_j,
    imm_o                    => dec_imm,
    rd_addr_o                => dec_rd_addr,
    rs1_addr_o               => dec_rs1_addr,
    rs2_addr_o               => dec_rs2_addr,
    rd_we_o                  => dec_rd_we,
    rd_src_o                 => dec_rd_src,
    rs1_re_o                 => open,  -- rs1 is read when the instruction arrives (WardRV_fsm_fetch)
    rs2_re_o                 => dec_rs2_re,
    alu_op_o                 => dec_alu_op,
    alu_src_a_sel_o          => dec_alu_src_a_sel,
    alu_src_b_sel_o          => dec_alu_src_b_sel,
    alu_inv_a_o              => dec_alu_inv_a,
    alu_inv_b_o              => dec_alu_inv_b,
    alu_res_we_o             => dec_alu_res_we,
    alu_pc_seq_i             => dec_alu_pc_seq,
    alu_branch_i             => dec_alu_branch,
    alu_muldiv_i             => muldiv_alu_load,
    alu_muldiv_inv_a_i       => muldiv_alu_inv_a,
    alu_muldiv_inv_b_i       => muldiv_alu_inv_b,
    alu_muldiv_a_lo_i        => muldiv_alu_a_lo,
    alu_muldiv_b_rs2_i       => muldiv_alu_b_rs2,
    muldiv_o                 => dec_muldiv,
    muldiv_op_o              => dec_muldiv_op,
    mem_req_o                => dec_dmem_req,
    mem_we_o                 => dec_dmem_we,
    mem_be_o                 => dec_dmem_be,
    mem_data_unsigned_o      => dec_dmem_data_unsigned,
    is_branch_o              => dec_is_branch,
    branch_use_flag_equal_o   => dec_branch_use_flag_equal,
    branch_use_flag_carry_o  => dec_branch_use_flag_carry,
    branch_use_flag_sign_o   => dec_branch_use_flag_sign,
    branch_flag_is_set_o     => dec_branch_flag_is_set,
    pc_sel_o                 => dec_pc_sel,
    csr_we_o                 => dec_csr_we,
    csr_re_o                 => dec_csr_re,
    csr_imm_o                => dec_csr_imm,
    csr_access_in_o          => dec_csr_access_in,
    inst_is_mret_o           => dec_inst_is_mret,
    inst_is_ecall_o          => dec_inst_is_ecall,
    inst_is_ebreak_o         => dec_inst_is_ebreak,
    inst_is_dret_o           => dec_inst_is_dret,
    illegal_o                => dec_illegal,
    inst_type_o              => dec_inst_type
  );

  --------------------------------------------------------------------
  -- CSR Instance
  --------------------------------------------------------------------
  -- CSR write and MRET effect only at the end of the instruction (WRITEBACK)
  csr_we                <= dec_csr_we       and writeback_last;
  inst_is_mret          <= dec_inst_is_mret and writeback_last;

  -- Without Zicsr : no CSR (read 0), no interrupt
  gen_zicsr_b : if not ZICSR
  generate
    csr_rdata_core <= (others => '0');
    csr_valid_core <= '0';
    csr_mtvec      <= (others => '0');
    trap_mirq      <= '0';
    trap_irq_timer <= '0';
  end generate gen_zicsr_b;

  gen_zicsr : if ZICSR
  generate
    csr_inst : entity asylum.WardRV_fsm_csr
    generic map (
      HARTID              => HARTID,
      RV32E               => RV32E,
      M                   => M,
      C                   => C
    )
    port map (
      clk_i               => clk_i,
      arst_b_i            => arst_b_i,
      csr_addr_i          => csr_addr,
      csr_we_i            => csr_we,
      csr_re_i            => dec_csr_re,
      csr_wdata_i         => alu_res_r,
      csr_rdata_o         => csr_rdata_core,
      csr_valid_o         => csr_valid_core,

      csr_mtvec_o         => csr_mtvec,

      trap_i              => trap,
      trap_cause_i        => trap_cause,
      trap_pc_i           => trap_pc,
  
      inst_is_mret_i      => inst_is_mret,
    
      meip_i              => meip_i,
      mtip_i              => mtip_i,
      trap_mirq_o         => trap_mirq,
      irq_timer_o         => trap_irq_timer
      );
  end generate gen_zicsr;

  -- The debug unit reads and writes its CSRs (dcsr, dpc, dscratch0) with CSR
  -- instructions, the breakpoint exception writes mepc and mcause
  assert ZICSR or not (DEBUG_ENABLE or EBREAK_EXCEPTION)
    report "WardRV_fsm : DEBUG_ENABLE and EBREAK_EXCEPTION need ZICSR"
    severity failure;

  -- Debug CSRs : 0 when not implemented
  csr_rdata             <= csr_rdata_core or dbg_csr_rdata;

  -- The CSR units read the CSR of the instruction in S_CSR and write it in
  -- S_WRITEBACK, at the address of the registered decoder. The value read
  -- (old value of a CSR instruction, mepc of MRET) goes to rs2_r (these
  -- instructions do not read rs2), the existence of the CSR to csr_valid_r :
  -- S_EXECUTE starts from registers. S_CSR is a cycle of its own (these
  -- instructions are rare) : read when the instruction arrives, the CSR was
  -- behind the decoding of its address, one of the longest paths of the core.
  -- The immediate register of a CSR instruction holds bits 31..12 of the
  -- instruction : the address of the CSR and zimm (MRET : the address of mepc)
  csr_addr              <= dec_imm(31 downto 20);
  csr_zimm              <= std_logic_vector(resize(unsigned(dec_imm(19 downto 15)), 32));

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      csr_valid_r <= '0';
    elsif rising_edge(clk_i) then
      if state_is_csr = '1' then
        csr_valid_r <= csr_valid_core or dbg_csr_valid;
      end if;
    end if;
  end process;

  --------------------------------------------------------------------
  -- Trap
  --------------------------------------------------------------------
  -- Interrupt taken at the end of WRITEBACK (masked in debug mode) : mepc is
  -- the next pc. The exceptions below (with Zicsr only) are found in the
  -- last cycle of S_EXECUTE and kept in exc_r : the next state (S_MEMORY or
  -- S_WRITEBACK) goes to S_TRAP in its first cycle, without request on the
  -- bus (dmem_kill) nor register, CSR or pc write (the instruction is
  -- abandoned ; mepc is its pc). The exception does not reach the next state
  -- of S_EXECUTE : it depends on the ALU (misaligned address or target), and
  -- the ALU, then the next state, then the data request in the same cycle
  -- were the critical path of the core. The breakpoint exception of the debug
  -- unit still goes to S_TRAP from S_EXECUTE. In debug mode (abstract
  -- command, program buffer) the exceptions do not trap : the instruction is
  -- abandoned, the FSM goes to S_DEBUG from S_EXECUTE, where the debug unit
  -- sets the pc to the exception entry of the ROM, which tells the Debug
  -- Module (abstractcs.cmderr = 3).
  trap_valid <= trap_mirq and not dbg_irq_mask;

  -- Illegal instruction : not an encoding of WardRV, DRET out of the debug
  -- mode, CSR address of no unit, write of a read-only CSR (bits 11..10 = 11)
  csr_access           <= dec_csr_re or dec_csr_we;
  exc_illegal          <= dec_illegal or (dec_inst_is_dret and not dbg_debug_mode) or
                          (csr_access and not csr_valid_r) or
                          (dec_csr_we and csr_addr(11) and csr_addr(10));
  exc_ecall            <= dec_inst_is_ecall;
  -- Target not aligned on 4 bytes (IALIGN = 32) : jump (alu_addr, JALR clears
  -- its bit 0 only), taken branch (pc + imm : bit 1 of imm). With C every
  -- target is aligned on 2 bytes (IALIGN = 16)
  is_jump              <= '1' when dec_pc_sel = PC_SEL_JUMP else '0';
  -- Bits 1..0 of the address (load, store) or of the target (jump), always a
  -- sum : with ALU_WIDTH = 32 from the adder, before the result multiplexer
  -- of the ALU (they depend on bits 1..0 of the sources only, the exceptions
  -- do not wait for the result) ; with slices, slice 0 is in alu_res_r.
  addr_lo              <= alu_sum_low when NB_SLICES = 1 else alu_addr(1 downto 0);
  exc_inst_misaligned  <= is_jump and addr_lo(1) when not C else '0';
  -- A taken branch to a misaligned target (imm(1), the pc is aligned) : the
  -- trap is taken from S_BRANCH (when the branch is taken : branch_taken_r), the
  -- comparison of S_EXECUTE (end of the sum) does not reach the exceptions.
  -- In debug mode (no S_BRANCH : exception entry of the ROM from S_EXECUTE)
  -- the condition of S_EXECUTE.
  exc_branch_misaligned <= dec_is_branch and branch_taken and dec_imm(1) when not C and ZICSR else '0';
  -- Data address not aligned on the size : halfword (be(1)) on an odd address,
  -- word (be(3)) not on a multiple of 4
  mem_misaligned       <= (dec_dmem_be(1) and addr_lo(0)) or (dec_dmem_be(3) and addr_lo(1));
  exc_load_misaligned  <= dec_dmem_req and not dec_dmem_we and mem_misaligned;
  exc_store_misaligned <= dec_dmem_req and     dec_dmem_we and mem_misaligned;

  exc_any    <= (exc_illegal or exc_ecall or exc_inst_misaligned or
                 exc_load_misaligned or exc_store_misaligned) when ZICSR else
                '0';
  exc        <= exc_any and not dbg_debug_mode;
  dbg_exc    <= (exc_any or exc_branch_misaligned) and dbg_debug_mode when DEBUG_ENABLE else '0';
  -- Priority (priv spec 3.1.15) : illegal instruction, then the environment
  -- call or a misaligned target, then a misaligned load / store. A load /
  -- store trigger (debug unit) comes before a misaligned load / store ; an
  -- illegal instruction (LD, SD ...) makes no access : the triggers do not
  -- see it (trig_mem_req)
  trig_mem_req <= dec_dmem_req and not exc_illegal;

  -- The load / store triggers are evaluated in the first cycle of S_MEMORY,
  -- when the address is in alu_res_r (at the end of S_EXECUTE it is behind
  -- the ALU). A trigger that fires keeps the request off the bus (dmem_kill)
  -- and the FSM leaves S_MEMORY (debug mode entry, or breakpoint exception) :
  -- the access is not made, as before.
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      trig_mem_first_r <= '0';
    elsif rising_edge(clk_i) then
      trig_mem_first_r <= execute_last and trig_mem_req;
    end if;
  end process;
  trig_mem_first <= state_is_memory and trig_mem_first_r when DEBUG_ENABLE and NB_TRIGGERS > 0 else '0';
  exc_code   <= MCAUSE_ILLEGAL(3 downto 0)          when exc_illegal          = '1' else
                MCAUSE_ECALL_M(3 downto 0)          when exc_ecall            = '1' else
                MCAUSE_INST_MISALIGNED(3 downto 0)  when exc_inst_misaligned  = '1' else
                MCAUSE_LOAD_MISALIGNED(3 downto 0)  when exc_load_misaligned  = '1' else
                MCAUSE_STORE_MISALIGNED(3 downto 0);

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      exc_r      <= '0';
      exc_code_r <= (others => '0');
    elsif rising_edge(clk_i) then
      if execute_last = '1' then
        exc_r      <= exc;
        exc_code_r <= exc_code;
      elsif not C and ZICSR and state_is_branch = '1' and exc_r = '0' and dec_imm(1) = '1' and branch_taken_r = '1' then
        exc_r      <= '1';                                 -- Taken branch to a misaligned target
        exc_code_r <= MCAUSE_INST_MISALIGNED(3 downto 0);
      end if;
    end if;
  end process;

  trap       <= state_is_trap;

  -- Information for a testbench : instruction retired (minstret of the
  -- privileged spec : the instructions that raise an exception do not retire,
  -- nor those of the debug mode)
  debug_o.instret    <= writeback_last and not dbg_debug_mode;
  debug_o.inst       <= inst;
  debug_o.compressed <= inst_compressed;
  trap_cause <= MCAUSE_BREAKPOINT                when dbg_trap_bkpt  = '1' else
                x"0000000" & exc_code_r          when exc_r          = '1' else
                MCAUSE_M_TIMER_INT               when trap_irq_timer = '1' else
                MCAUSE_M_EXT_INT;
  trap_pc    <= pc_r;

  --------------------------------------------------------------------
  -- Register File Instance
  --------------------------------------------------------------------

  -- We only perform a Write Back to the Register File if the FSM is in the 
  -- WRITEBACK state AND the instruction actually targets a destination register.
  regfile_rd_we    <= dec_rd_we and writeback_last;

  -- Writeback data multiplexer: 
  -- selects between the ALU result or the load data (alu_res_r), the CSR or
  -- the link address (PC+4).
  regfile_rd_wdata <= pc_link      when dec_rd_src = RD_SRC_PC_PLUS4 else -- PC + 4 (link of JAL / JALR)
                      (0 => branch_taken_r, others => '0') when dec_rd_src = RD_SRC_CMP else -- SLT, SLTU : result of the comparison
                      rs2_r        when dec_rd_src = RD_SRC_CSR      else -- Value of the CSR (read in S_CSR)
                      alu_res_r; --when dec_rd_src = RD_SRC_ALU (result of the ALU, or data of a load written at the end of S_MEMORY)
                      
  -- rs1 and rs2 are read before S_EXECUTE, which starts from registers (the
  -- read of the register file and the ALU in the same cycle were the
  -- critical path) : rs1 when the instruction arrives (S_FETCH_DECODE, from
  -- WardRV_fsm_fetch, kept in alu_res_r), rs2 kept in rs2_r (source B of the
  -- ALU, data of a store). Two read ports : rs2 with rs1 ; one read port :
  -- rs2 on port 1 in S_RS2, a cycle more for the instructions that read it.
  -- (with two read ports, port 1 only reads rs1 : no register of the
  -- address of rs2)
  rs_re            <= fetch_rs1_re   when RF_READ_PORTS = 2 or state_is_fetch_decode = '1' else dec_rs2_re and (state_is_rs2 or state_is_pc_seq);
  rs_addr          <= fetch_rs1_addr when RF_READ_PORTS = 2 or state_is_fetch_decode = '1' else dec_rs2_addr;

  inst_regfile : entity asylum.WardRV_fsm_regfile
  generic map (
    RV32E       => RV32E,
    READ_PORTS  => RF_READ_PORTS
  )
  port map (
    clk_i       => clk_i,
    arst_b_i    => arst_b_i,
    rs1_re_i    => rs_re,
    rs1_addr_i  => rs_addr,
    rs1_rdata_o => rs_val,
    rs2_re_i    => fetch_rs2_re,
    rs2_addr_i  => fetch_rs2_addr,
    rs2_rdata_o => rs2_val,
    rd_addr_i   => dec_rd_addr,
    rd_wdata_i  => regfile_rd_wdata,
    rd_we_i     => regfile_rd_we
  );

  --------------------------------------------------------------------
  -- ALU Control Process (Combinatorial)
  --------------------------------------------------------------------
  -- This combinatorial process determines the ALU's operation and input sources
  -- for the current FSM state. This is crucial for sharing the single ALU
  -- across different instruction phases (PC increment, address calculation,
  -- branch comparison, and general arithmetic/logic operations).
  process(all)
  begin
    -- ALU sources and operation : the registers of the decoder hold the
    -- controls of the cycle (pc + 4 in S_FETCH_DECODE, the operation of the
    -- instruction in S_EXECUTE, the target of a branch in S_BRANCH, each
    -- operation of a multiplication / division)
    alu_op        <= dec_alu_op;
    alu_src_a_sel <= dec_alu_src_a_sel;
    alu_src_b_sel <= dec_alu_src_b_sel;
    alu_inv_a     <= dec_alu_inv_a;
    alu_inv_b     <= dec_alu_inv_b;

    -- ALU_WIDTH = 8 : the other slices of pc + 4 in S_PC_SEQ, after the
    -- arrival of the instruction (the registers hold its controls)
    if NB_SLICES > 1 and state_is_pc_seq = '1'
    then
      alu_op        <= ALU_ADD;
      alu_src_a_sel <= ALU_SRC_A_PC;
      alu_src_b_sel <= ALU_SRC_B_IMM_4;
      alu_inv_a     <= '0';
      alu_inv_b     <= '0';
    end if;
  end process;

  --------------------------------------------------------------------
  -- ALU Instance
  -- Connects selected sources to the ALU component. The sources stay the
  -- same during an operation, but their registers are written slice by
  -- slice : slice i of alu_res_r (S_EXECUTE) is read and overwritten in the
  -- same cycle, each slice is read once. A shift of several passes reads its
  -- own result in alu_res_r (src_shift_i).
  --------------------------------------------------------------------
  -- The decoder loads the ALU controls of pc + 4 in the states that go to
  -- S_FETCH_DECODE (they do not use the ALU ; from the state alone : it does
  -- not wait for the trap or the debug request that sends them elsewhere),
  -- the ones of the target at the end of S_EXECUTE of a branch
  dec_alu_pc_seq <= state_is_reset or state_is_writeback or state_is_trap or state_is_debug;
  dec_alu_branch <= execute_last and dec_is_branch;

  alu_src_a <= pc_r          when alu_src_a_sel = ALU_SRC_A_PC    else 
               muldiv_src_a  when (ZMMUL or M) and alu_src_a_sel = ALU_SRC_A_MULDIV else
               alu_res_r;  --when alu_src_a_sel = ALU_SRC_A_RS1 : rs1, read in S_FETCH_DECODE, or zimm of a CSR instruction, loaded in S_CSR

  alu_src_b <= dec_imm       when alu_src_b_sel = ALU_SRC_B_IMM   else
               C_IMM_4       when alu_src_b_sel = ALU_SRC_B_IMM_4 else -- pc + 4
               rs2_r;      --when alu_src_b_sel = ALU_SRC_B_RS2, or ALU_SRC_B_CSR (value of the CSR in rs2_r)
               
  --------------------------------------------------------------------
  -- ALU : multi-cycle with ALU_WIDTH < 32 (one slice per cycle) or a
  -- shift of more than SHIFT_STEP bits (one pass of the slices per
  -- SHIFT_STEP bits) ; S_EXECUTE, S_BRANCH and S_PC_SEQ last until alu_done.
  --------------------------------------------------------------------
  -- The slice counter wraps to 0 after alu_done (the next operation starts
  -- with the first slice)
  -- The ALU computes in S_EXECUTE, S_BRANCH, and with ALU_WIDTH = 8 (one
  -- slice per cycle) for pc + 4 : when the instruction arrives and in S_PC_SEQ
  alu_run        <= state_is_execute or state_is_branch or state_is_pc_seq or inst_ready when NB_SLICES > 1 else
                    state_is_execute or state_is_branch;
  execute_done   <= muldiv_done when dec_muldiv = '1' else alu_done;
  execute_last   <= state_is_execute   and execute_done;
  -- S_WRITEBACK : one cycle (it does not use the ALU). No effect of an
  -- instruction that raised an exception.
  writeback_last <= state_is_writeback and not exc_r;

  alu_sum_low    <= alu_sum(1 downto 0);

  inst_alu : entity asylum.WardRV_fsm_alu
  generic map (
    ALU_WIDTH  => ALU_WIDTH,
    SHIFT_STEP => SHIFT_STEP
  )
  port map (
    clk_i      => clk_i,
    arst_b_i   => arst_b_i,
    run_i      => alu_run,
    op_i       => alu_op,
    inv_a_i    => alu_inv_a,
    inv_b_i    => alu_inv_b,
    cmp_signed_i => dec_branch_use_flag_sign,
    src_a_i    => alu_src_a,
    src_shift_i=> alu_res_r,
    src_b_i    => alu_src_b,
    res_o      => alu_res,
    slice_en_o => alu_slice_en,
    done_o     => alu_done,
    equal_o    => alu_equal,
    sum_o      => alu_sum,
    carry_o    => alu_carry
  );

  --------------------------------------------------------------------
  -- Multiplication / division (ZMMUL, M) : 33 to 36 ALU operations in
  -- S_EXECUTE (their controls are loaded one after the other in the ALU
  -- control registers of the decoder), rs1 in alu_res_r and rs2 in rs2_r ; alu_res_r is the
  -- low word of the product (the quotient), it holds the result at the end
  -- (written back as an ALU result)
  --------------------------------------------------------------------
  gen_zmmul : if ZMMUL or M
  generate
    muldiv_run <= state_is_execute and dec_muldiv;

    inst_muldiv : entity asylum.WardRV_fsm_muldiv
    generic map (
      ALU_WIDTH      => ALU_WIDTH,
      DIV            => M
    )
    port map (
      clk_i          => clk_i,
      arst_b_i       => arst_b_i,
      run_i          => muldiv_run,
      op_i           => dec_muldiv_op,
      lo_i           => alu_res_r,
      rs2_i          => rs2_r,
      alu_load_o     => muldiv_alu_load,
      alu_inv_a_o    => muldiv_alu_inv_a,
      alu_inv_b_o    => muldiv_alu_inv_b,
      alu_a_lo_o     => muldiv_alu_a_lo,
      alu_b_rs2_o    => muldiv_alu_b_rs2,
      alu_src_a_o    => muldiv_src_a,
      alu_sum_i      => alu_sum,
      alu_slice_en_i => alu_slice_en,
      alu_done_i     => alu_done,
      alu_carry_i    => alu_carry,
      lo_keep_o      => muldiv_lo_keep,
      lo_we_o        => muldiv_lo_we,
      lo_o           => muldiv_lo,
      q_we_o         => muldiv_q_we,
      q_o            => muldiv_q,
      done_o         => muldiv_done
    );
  end generate gen_zmmul;

  gen_zmmul_b : if not (ZMMUL or M)
  generate
    muldiv_run       <= '0';
    muldiv_alu_load  <= '0';
    muldiv_alu_inv_a <= '0';
    muldiv_alu_inv_b <= '0';
    muldiv_alu_a_lo  <= '0';
    muldiv_src_a     <= (others => '0');
    muldiv_alu_b_rs2 <= '0';
    muldiv_lo_keep   <= '0';
    muldiv_lo_we     <= '0';
    muldiv_lo        <= (others => '0');
    muldiv_q_we      <= '0';
    muldiv_q         <= '0';
    muldiv_done      <= '0';
  end generate gen_zmmul_b;

  -- alu_res_r holds rs1 from S_FETCH_DECODE to S_EXECUTE (source A of the ALU),
  -- then the ALU result across multiple FSM cycles. For example, a memory
  -- address calculated in S_EXECUTE needs to be held until S_MEMORY, a jump
  -- target until S_WRITEBACK. Each cycle writes its slice (a shift of
  -- several passes : the source of the next pass).
  -- A multiplication / division : kept during a step (written shifted at its
  -- end), written by the ALU in its setup and result phases. A load : the
  -- data, at the end of S_MEMORY (the address is no longer needed).
  -- The values that do not come from the ALU are known early in the cycle :
  -- they are selected apart (alu_res_r_other, attribute keep : the synthesis
  -- does not merge it with the logic around it), the result of the ALU,
  -- which arrives last, crosses one multiplexer.
  -- A CSR instruction with an immediate (CSRRWI / CSRRSI / CSRRCI) : zimm
  -- replaces rs1 in S_CSR (the operand of the instruction). CSRRW / CSRRWI :
  -- the new value of the CSR is this operand, S_EXECUTE does not write the
  -- result of the ALU (dec_alu_res_we).
  alu_res_r_other     <= rs_val     when state_is_fetch_decode = '1' else  -- rs1
                         dmem_rdata when state_is_memory       = '1' else  -- Data of a load
                         muldiv_lo  when (ZMMUL or M) and muldiv_run = '1' else  -- Multiplication / division
                         csr_zimm;                                         -- zimm (S_CSR)
  alu_res_r_other_sel <= state_is_fetch_decode or state_is_memory or state_is_csr or (muldiv_run and muldiv_lo_we);
  alu_res_r_we <= inst_ready or (state_is_execute and dec_alu_res_we and not (muldiv_run and muldiv_lo_keep)) or
                  (state_is_csr and dec_csr_imm) or
                  state_is_branch or -- Target of a taken branch
                  (state_is_memory and dmem_ready and not dec_dmem_we);
  -- rs2 of the instruction : read when it arrives (two read ports) or in
  -- S_RS2 (one read port), held until S_MEMORY (data of a store). A CSR
  -- instruction or MRET (no rs2) : the value of the CSR, read in S_CSR
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      rs2_r <= (others => '0');
    elsif rising_edge(clk_i) then
      if state_is_csr = '1' then
        rs2_r <= csr_rdata;
      elsif RF_READ_PORTS = 2 and inst_ready = '1' then
        rs2_r <= rs2_val;
      elsif state_is_rs2 = '1' or (RF_READ_PORTS = 1 and state_is_pc_seq = '1' and dec_rs2_re = '1') then
        rs2_r <= rs_val;
      end if;
    end if;
  end process;

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      alu_res_r <= (others => '0');
      elsif rising_edge(clk_i)
    then
      if (alu_res_r_we = '1')
      then
        if alu_res_r_other_sel = '1'
        then
          alu_res_r <= alu_res_r_other;
        else
          for i in 0 to NB_SLICES-1 loop
            if alu_slice_en(i) = '1' then
              alu_res_r(ALU_WIDTH*i+ALU_WIDTH-1 downto ALU_WIDTH*i) <= alu_res;
            end if;
          end loop;
        end if;
        -- Step of a division : the bit of the quotient, known at the end of
        -- the adder, goes straight to bit 0 (the other bits : muldiv_lo)
        if M and muldiv_q_we = '1'
        then
          alu_res_r(0) <= muldiv_q;
        end if;
      end if;
    end if;
  end process;
  -- Note: the other ALU uses go to their own registers (pc + 4 :
  -- pc_seq_next_r, comparison of a branch or of SLT / SLTU : branch_taken_r).

  alu_addr     <= with_top(alu_res_r, alu_res);

  --------------------------------------------------------------------
  -- Memory
  -- This section handles the data memory interface (DMEM) for loads and stores.
  --------------------------------------------------------------------
  --------------------------------------------------------------------
  -- With an 8-bit ALU, one byte per request : an SBI bus of 8 bits needs no
  -- bridge (sbi_WardRV_fsm)
  dmem_inst : entity asylum.WardRV_fsm_memory
  generic map (
    BYTE_ACCESS         => ALU_WIDTH = 8
  )
  port map (
    clk_i               => clk_i,
    arst_b_i            => arst_b_i,
    
    dmem_valid_i        => dmem_valid,
    dmem_kill_i         => dmem_kill,
    addr_i              => alu_res_r,
    wdata_i             => rs2_r,   -- rs2 (S_MEMORY)
    we_i                => dec_dmem_we,
    be_i                => dec_dmem_be,
    data_unsigned_i     => dec_dmem_data_unsigned,
    
    dmem_ready_o        => dmem_ready,
    dmem_rdata_o        => dmem_rdata,
    
    dmem_ini_o          => dmem_ini,
    dmem_tgt_i          => dmem_tgt
  );

  -- Request : from the decoder alone in the last cycle of S_EXECUTE (not
  -- from the next state, which depends on the exceptions), then until the
  -- answer in S_MEMORY. WardRV_fsm_memory registers it : in the next cycle,
  -- dmem_kill keeps it off the bus when the instruction raised an exception
  -- (exc_r) or the FSM went elsewhere than S_MEMORY (debug)
  dmem_valid <= (execute_last    and dec_dmem_req) or
                (state_is_memory and not dmem_ready and not exc_r);
  dmem_kill  <= not state_is_memory or exc_r;
  -- A load / store trigger fires (first cycle of S_MEMORY) : the request does
  -- not go on the data bus (WardRV_fsm_debug_bus ; not on the way to the debug
  -- memory : a trigger never fires in debug mode)
  trig_kill  <= trig_mem_first and (dbg_exception or dbg_pc_we);


  --------------------------------------------------------------------
  -- Debug (RISC-V Debug Spec 1.0)
  -- WardRV_fsm_debug     : debug mode, debug CSRs, triggers, breakpoint
  --                        exception, debug mode entry / exit (dbg_pc)
  -- WardRV_fsm_debug_bus : in debug mode, the accesses to 0xFFFF_F800 go to
  --                        the debug memory of the Debug Module (dbg_mem)
  -- With the default generics every dbg_* signal is '0' and the buses are
  -- wires : the core is the one described in the other sections.
  --------------------------------------------------------------------
  inst_debug : entity asylum.WardRV_fsm_debug
  generic map (
    DEBUG_ENABLE         => DEBUG_ENABLE,
    NB_TRIGGERS          => NB_TRIGGERS,
    EBREAK_EXCEPTION     => EBREAK_EXCEPTION,
    RESETHALTREQ_ENABLE  => RESETHALTREQ_ENABLE,
    TRIGGER_RANGE_ENABLE => TRIGGER_RANGE_ENABLE,
    C                    => C
  )
  port map (
    clk_i                => clk_i,
    arst_b_i             => arst_b_i,
    state_is_reset_i     => state_is_reset,
    state_is_execute_i   => execute_last,
    state_is_memory_i    => trig_mem_first,
    state_is_writeback_i => writeback_last,
    state_is_trap_i      => state_is_trap,
    pc_i                 => pc_r,
    pc_next_i            => pc_next,
    inst_is_ebreak_i     => dec_inst_is_ebreak,
    inst_is_dret_i       => dec_inst_is_dret,
    exc_i                => dbg_exc,
    mem_req_i            => trig_mem_first,
    mem_we_i             => dec_dmem_we,
    mem_addr_i           => alu_res_r,
    irq_i                => trap_valid,
    csr_addr_i           => csr_addr,
    csr_we_i             => csr_we,
    csr_wdata_i          => alu_res_r,
    csr_rdata_o          => dbg_csr_rdata,
    csr_valid_o          => dbg_csr_valid,
    dbg_hart_req_i       => dbg_hart_req_i,
    debug_mode_o         => dbg_debug_mode,
    irq_mask_o           => dbg_irq_mask,
    exception_o          => dbg_exception,
    trap_bkpt_o          => dbg_trap_bkpt,
    pc_we_o              => dbg_pc_we,
    pc_reenter_o         => dbg_pc_reenter,
    pc_o                 => dbg_pc
  );

  inst_debug_bus : entity asylum.WardRV_fsm_debug_bus
  generic map (
    DEBUG_ENABLE         => DEBUG_ENABLE
  )
  port map (
    clk_i                => clk_i,
    arst_b_i             => arst_b_i,
    debug_mode_i         => dbg_debug_mode,
    trig_kill_i          => trig_kill,
    core_imem_ini_i      => imem_ini,
    core_imem_tgt_o      => imem_tgt,
    core_dmem_ini_i      => dmem_ini,
    core_dmem_tgt_o      => dmem_tgt,
    imem_ini_o           => imem_ini_o,
    imem_tgt_i           => imem_tgt_i,
    dmem_ini_o           => dmem_ini_o,
    dmem_tgt_i           => dmem_tgt_i,
    dbg_mem_ini_o        => dbg_mem_ini_o,
    dbg_mem_tgt_i        => dbg_mem_tgt_i
  );

  --------------------------------------------------------------------
  -- Program Counter Logic
  -- This section manages the Program Counter (PC) updates, including
  -- sequential execution, branches, and jumps.
  --------------------------------------------------------------------

  -- Evaluate if a branch should be taken based on ALU flags (equal, carry : the
  -- comparison, signed or unsigned as the decoder asks, cmp_signed_i)
  -- and the decoded branch condition from the instruction.
  branch_taken <= '1' when(((alu_equal and  dec_branch_use_flag_equal) or
                            (alu_carry and (dec_branch_use_flag_carry or dec_branch_use_flag_sign))) = dec_branch_flag_is_set)
                   else '0';
  -- Next PC Mux (S_WRITEBACK, from registers) : jump target (alu_res_r, from
  -- S_EXECUTE : JAL, JALR, MRET with 0 + mepc), target of a taken branch
  -- (alu_res_r, from S_BRANCH), or pc + 4 / pc + 2 (pc_seq_next_r)
  pc_next      <= csr_mtvec                     when trap = '1' else
                  alu_res_r and PC_MASK         when dec_pc_sel = PC_SEL_JUMP or (dec_is_branch = '1' and branch_taken_r = '1') else
                  pc_seq_next_r;
  pc_link      <= pc_seq_next_r;

  -- pc + 4 by the ALU, which computes nothing else then : when the
  -- instruction arrives (S_FETCH_DECODE), and with ALU_WIDTH = 8 its other
  -- slices in S_PC_SEQ. The next pc of S_WRITEBACK and the link of JAL / JALR
  -- come from this register.
  -- C : pc + 2 of a compressed instruction needs no other addition :
  --   * on a low half  (pc(1) = 0) : the same word, bit 1 set
  --   * on an upper half (pc(1) = 1) : the next word, pc + 4 with bit 1 cleared
  -- bit 1 is pc(1) xor compressed in both cases (and for pc + 4). The flag of
  -- the compressed instruction, known late (it comes from the instruction
  -- that arrives), selects after the adder, not in front of it.
  pc_seq_compressed <= '0'                 when not C                       else
                       fetch_compressed_in when state_is_fetch_decode = '1' else
                       inst_compressed;
  pc_seq_same_word  <= pc_seq_compressed and not pc_r(1);

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      pc_seq_next_r <= (others => '0');
    elsif rising_edge(clk_i) then
      if inst_ready = '1' or state_is_pc_seq = '1' then
        for i in 0 to NB_SLICES-1 loop
          if alu_slice_en(i) = '1' then
            if pc_seq_same_word = '1' then
              pc_seq_next_r(ALU_WIDTH*i+ALU_WIDTH-1 downto ALU_WIDTH*i) <= pc_r(ALU_WIDTH*i+ALU_WIDTH-1 downto ALU_WIDTH*i);
            else
              pc_seq_next_r(ALU_WIDTH*i+ALU_WIDTH-1 downto ALU_WIDTH*i) <= alu_res;
            end if;
            if i = 0 then
              pc_seq_next_r(1) <= pc_r(1) xor pc_seq_compressed;
            end if;
          end if;
        end loop;
      end if;
    end if;
  end process;

  -- Debug : debug mode entry (0xFFFF_F800) or exit (dpc)
  pc_r_next    <= dbg_pc when dbg_pc_we = '1' else
                  pc_next;

  -- The comparison is done in S_EXECUTE (rs1 in alu_res_r, rs2 in rs2_r or the
  -- immediate), its result is kept in branch_taken_r : a branch is taken, or
  -- the value of SLT / SLTU / SLTI / SLTIU (the comparison of BLT / BLTU),
  -- written to rd in S_WRITEBACK
  branch_taken_r_we <= execute_last when dec_is_branch = '1' or dec_rd_src = RD_SRC_CMP else '0';
  pc_r_we           <= writeback_last or state_is_trap or dbg_pc_we; -- We update the PC at the end of the WRITEBACK stage, so it's ready for the next instruction.


  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      pc_r           <= RESET_ADDR;
      pc_is_seq_r       <= '0';
      branch_taken_r <= '0';
    elsif rising_edge(clk_i)
    then
      if (branch_taken_r_we = '1')
      then
        branch_taken_r <= branch_taken;
      end if;

      if (pc_r_we = '1')
      then
        pc_r        <= pc_r_next;
        pc_is_seq_r <= pc_is_seq_next;
      end if;

    end if;
  end process;

  --------------------------------------------------------------------
  -- FSM Control Path
  -- This section defines the FSM's outputs (control signals) and state
  -- transition logic, acting as the "orchestrator" of the processor.
  --------------------------------------------------------------------
  state_is_reset           <= '1' when state_r = S_RESET            else '0';
  state_is_fetch_decode    <= '1' when state_r = S_FETCH_DECODE     else '0';
  state_is_rs2             <= '1' when state_r = S_RS2              else '0';
  state_is_csr             <= '1' when state_r = S_CSR              else '0';
  state_is_debug           <= '1' when state_r = S_DEBUG            else '0';
  state_is_branch          <= '1' when state_r = S_BRANCH           else '0';
  state_is_pc_seq          <= '1' when state_r = S_PC_SEQ           else '0';
  state_is_execute         <= '1' when state_r = S_EXECUTE          else '0';
  state_is_memory          <= '1' when state_r = S_MEMORY           else '0';
  state_is_writeback       <= '1' when state_r = S_WRITEBACK        else '0';
  state_is_trap            <= '1' when state_r = S_TRAP             else '0';


  -- State Transition Logic: Defines how the FSM moves from one state to another.
  -- Each state's transition depends on the instruction type and external ready signals.
  process(all)
  begin
    state_r_next <= state_r;
    -- Instruction request : in S_FETCH_DECODE and in the cycle before it (it
    -- never depends on imem_ready)
    imem_valid   <= '0';

    -- Debug mode entry / exit (dbg_pc_we, pc <= dbg_pc) : only at the end of
    -- S_RESET, S_EXECUTE (the instruction is abandoned), S_WRITEBACK and
    -- S_TRAP. It goes to S_DEBUG : the instruction request waits for the
    -- new debug mode, which selects the memory.
    case state_r is
      -- Reset state: Initialize PC and transition to Fetch
      when S_RESET =>
        if dbg_pc_we = '1' then
          state_r_next <= S_DEBUG;
        else
          state_r_next <= S_FETCH_DECODE;
          imem_valid   <= '1';
        end if;

      -- S_FETCH_DECODE: wait for the instruction (requested in the previous
      -- cycle). When it arrives, rs1 is read (kept in alu_res_r), rs2 too
      -- with two read ports (rs2_r), and the instruction is written in the
      -- instruction register : S_EXECUTE, or S_RS2 to read rs2 (one port).
      when S_FETCH_DECODE =>
        imem_valid   <= '1';
        if imem_ready = '1' then
          if NB_SLICES > 1 then
            state_r_next <= S_PC_SEQ;
          elsif RF_READ_PORTS = 1 and fetch_rs2_re = '1' then
            state_r_next <= S_RS2;
          elsif ZICSR and dec_csr_access_in = '1' then
            state_r_next <= S_CSR;
          else
            state_r_next <= S_EXECUTE;
          end if;
        end if;

      -- S_PC_SEQ (ALU_WIDTH = 8) : the other slices of pc + 4 ; with one read
      -- port, rs2 is read in rs2_r
      when S_PC_SEQ =>
        if alu_done = '1' then
          if ZICSR and csr_access = '1' then
            state_r_next <= S_CSR;
          else
            state_r_next <= S_EXECUTE;
          end if;
        end if;

      -- S_RS2 (one read port) : rs2 is read in rs2_r
      when S_RS2 =>
        state_r_next <= S_EXECUTE;

      -- S_CSR (CSR instruction, MRET) : the CSR is read in rs2_r
      when S_CSR =>
        state_r_next <= S_EXECUTE;

      when S_EXECUTE =>
          -- Multi-cycle ALU (slices, passes of a shift) or multiplication :
          -- the last cycle decides
          if execute_done = '0' then
              state_r_next <= S_EXECUTE;
          -- Debug : the instruction is abandoned, trap (breakpoint exception)
          -- or debug mode entry / exit
          elsif dbg_exception = '1' then
              state_r_next <= S_TRAP;
          elsif dbg_pc_we = '1' then
              state_r_next <= S_DEBUG;
          -- Exception of the instruction (illegal, misaligned, ECALL) : kept
          -- in exc_r, the trap is taken by the next state ; in debug mode :
          -- exception entry of the ROM (pc written in S_DEBUG)
          elsif dbg_exc = '1' then
              state_r_next <= S_DEBUG;
          -- Fork the execution flow based on instruction requirements
          -- (a branch, taken or not : its target is computed in S_BRANCH :
          -- the next state does not depend on the comparison, which comes
          -- from the carry of the ALU)
          elsif dec_is_branch = '1' then
              state_r_next <= S_BRANCH;
          elsif dec_dmem_req = '1' then
              state_r_next <= S_MEMORY;
          else
              state_r_next <= S_WRITEBACK;
          end if;

      -- S_MEMORY: Request data from memory (load/store). Wait for memory ready.
      -- S_BRANCH (branch, taken or not) : the ALU computes the target (one
      -- cycle per slice) ; S_WRITEBACK uses it when the branch is taken
      -- (branch_taken_r)
      when S_BRANCH =>
        if NB_SLICES = 1 or alu_done = '1' then
          state_r_next <= S_WRITEBACK;
        end if;

      -- An exception of S_EXECUTE (exc_r) : trap, no access (dmem_kill)
      when S_MEMORY =>
        -- A load / store trigger (first cycle) comes before the exception
        -- of the instruction (a misaligned address)
        if trig_mem_first = '1' and dbg_exception = '1' then
          state_r_next <= S_TRAP;
        elsif trig_mem_first = '1' and dbg_pc_we = '1' then
          state_r_next <= S_DEBUG;
        elsif exc_r = '1' then
          state_r_next <= S_TRAP;
        elsif dmem_ready = '1' then
          state_r_next <= S_WRITEBACK;
        end if;

      -- S_WRITEBACK: Write result to register file and update PC. Transitions back to S_FETCH_DECODE.
      -- An exception of S_EXECUTE (exc_r) : trap, no write (writeback_last)
      when S_WRITEBACK =>
        if exc_r = '1' then
          state_r_next <= S_TRAP;
        elsif trap_valid = '1' then
          state_r_next <= S_TRAP;
        elsif dbg_pc_we = '1' then   -- Halt / single step after the instruction
          state_r_next <= S_DEBUG;
        else
          state_r_next <= S_FETCH_DECODE;
          imem_valid   <= '1';
        end if;

      -- S_TRAP : pc <= mtvec, mepc and mcause written (WardRV_fsm_csr)
      when S_TRAP =>
        if dbg_pc_we = '1' then      -- Halt / single step after the trap
          state_r_next <= S_DEBUG;
        else
          state_r_next <= S_FETCH_DECODE;
          imem_valid   <= '1';
        end if;

      -- S_DEBUG: after a debug mode entry / exit (rare), the instruction
      -- request goes out with the new pc and the new debug mode ; after an
      -- exception in debug mode, the debug unit writes the pc (exception
      -- entry of the ROM) in this cycle
      when S_DEBUG =>
        state_r_next <= S_FETCH_DECODE;
        imem_valid   <= '1';

      when others =>
    end case;
  end process;

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      state_r          <= S_RESET;

      elsif rising_edge(clk_i) then

        state_r <= state_r_next;

    end if;

  end process;

  -- synthesis translate_off

  -- Checks of the assumptions of the FSM
  process(clk_i)
  begin
    if rising_edge(clk_i) and arst_b_i = '1' then
      -- The debug unit changes the pc only at the end of these states (they
      -- test dbg_pc_we), and in S_DEBUG after an exception in debug mode
      assert dbg_pc_we /= '1' or state_is_reset = '1' or execute_last = '1' or writeback_last = '1' or state_is_trap = '1' or state_r = S_DEBUG or trig_mem_first = '1'
        report "WardRV_fsm : debug mode entry / exit (dbg_pc_we) in an unexpected state"
        severity failure;
    end if;
  end process;

  -- rs1 of the instruction for the report (alu_res_r holds the result in
  -- S_WRITEBACK), and its pc
  process(clk_i)
  begin
    if rising_edge(clk_i) and inst_ready = '1'
    then
      rs1_report_r <= rs_val;
      pc_report_r  <= pc_r;
    end if;
    if rising_edge(clk_i) and state_is_memory = '1'
    then
      addr_report_r <= alu_res_r;
    end if;
  end process;

  --------------------------------------------------------------------
  -- Simulation-Only Reporting Process
  -- This block accumulates instruction data throughout the cycles 
  -- and prints a summary during Writeback.
  --------------------------------------------------------------------
  process(clk_i, arst_b_i)
    variable v_report : inst_t;
  begin
    if arst_b_i = '0' then

      elsif rising_edge(clk_i) then
        case state_r is

          when S_WRITEBACK =>
            if exc_r = '0' then
              v_report           := INST_UNKNOWN;
              v_report.pc        := to_bitvector(pc_report_r);
              v_report.inst      := to_bitvector(imem_rdata);
              v_report.inst_type := dec_inst_type;
              v_report.rd        := to_integer(unsigned(dec_rd_addr));
              v_report.rs1       := to_integer(unsigned(dec_rs1_addr));
              v_report.rs2       := to_integer(unsigned(dec_rs2_addr));
              v_report.imm_i     := to_bitvector(dec_imm_i);
              v_report.imm_s     := to_bitvector(dec_imm_s);
              v_report.imm_b     := to_bitvector(dec_imm_b);
              v_report.imm_u     := to_bitvector(dec_imm_u);
              v_report.imm_j     := to_bitvector(dec_imm_j);
              v_report.op1       := to_bitvector(rs1_report_r);
              v_report.op2       := to_bitvector(rs2_r);
              v_report.mem_addr  := to_bitvector(addr_report_r);
              v_report.mem_be    := to_bitvector(dmem_ini.be     );
              v_report.mem_rdata := to_bitvector(alu_res_r);
              v_report.res       := to_bitvector(regfile_rd_wdata);
              v_report.npc       := to_bitvector(pc_r_next);

              if VERBOSE
              then
                print_inst(v_report, "exec_fsm.log");
              end if;
            end if;
        when others => null;
      end case;

    end if;

  end process;
  -- synthesis translate_on

end architecture behavioural;