-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : WardRV_fsm.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: 
-- This module implements the main control logic for the WardRV processor.
-- It uses a multi-cycle Finite State Machine (FSM) approach to minimize area 
-- by sharing a single ALU across different execution phases (Fetch, Exec, Mem).
-- The FSM orchestrates the data flow, ensuring that each instruction progresses
-- through the necessary stages (Fetch, Decode, Execute, Memory, Writeback)
-- using shared hardware resources efficiently.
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
-- 2026-12-18  1.7      mrosiere pc_seq_r removed : the ALU computes pc + 4 in
--                               S_WRITEBACK (was S_FETCH, kept in pc_seq_r)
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
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.RV_pkg.all;
use     asylum.WardRV_stats_pkg.all;
use     asylum.WardRV_decode_pkg.all;
use     asylum.WardRV_fsm_alu_pkg.all;
use     asylum.WardRV_debug_pkg.all;

entity WardRV_fsm is
  generic (
  --VENDORID   : std_logic_vector(31 downto 0) := (others => '0');
    HARTID     : std_logic_vector(31 downto 0) := (others => '0');
    RESET_ADDR : std_logic_vector(31 downto 0) := (others => '0');
    RV32E      : boolean                       := false; -- RV32E base (16 registers) instead of RV32I
    ZICSR      : boolean                       := true;  -- Zicsr : CSRs, interrupt (needed by the debug options)
    ALU_WIDTH  : positive                      := 32;    -- Bits computed by the ALU per cycle (8 or 32)
    SHIFT_STEP : positive                      := 32;    -- Bits shifted per cycle (1, 2, 4, 8, 16 or 32 : one cycle), limited to ALU_WIDTH
    VERBOSE    : boolean                       := true;

    -- Debug (RISC-V Debug Spec 1.0, see WardRV_fsm_debug)
    DEBUG_ENABLE         : boolean := false; -- Debug mode, for the Debug Module WardRV_dbg_dm
    NB_TRIGGERS          : natural := 0;     -- Hardware breakpoints / watchpoints (needs DEBUG_ENABLE)
    EBREAK_EXCEPTION     : boolean := false; -- EBREAK raises a breakpoint exception
    RESETHALTREQ_ENABLE  : boolean := false; -- Halt before the first instruction on request
    TRIGGER_RANGE_ENABLE : boolean := false  -- Triggers : match >= / < and chain (address ranges)
  );
  port (
    clk_i      : in  std_logic;
    arst_b_i   : in  std_logic;

    -- Instruction Interface
    imem_ini_o : out imem_ini_t;
    imem_tgt_i : in  imem_tgt_t;

    -- Data Interface
    dmem_ini_o  : out dmem_ini_t;
    dmem_tgt_i  : in  dmem_tgt_t;

    -- Interruption Interface
    meip_i     : in  std_logic;

    -- Debug Interface (DEBUG_ENABLE) : to / from WardRV_dbg_dm
    dbg_hart_req_i : in  dbg_hart_req_t := DBG_HART_REQ_NULL; -- Halt requests
    dbg_mem_ini_o  : out dmem_ini_t;                          -- Debug memory (debug mode)
    dbg_mem_tgt_i  : in  dmem_tgt_t     := DMEM_TGT_NULL
  );
end entity WardRV_fsm;

architecture behavioural of WardRV_fsm is
  constant C_IMM_4 : std_logic_vector(31 downto 0) := (2 => '1', others => '0');

  -- ALU slices : ALU_WIDTH bits per cycle
  constant NB_SLICES : positive := 32 / ALU_WIDTH;
  -- A pass of a shift moves the bits of a slice to the next one at most
  constant C_SHIFT_STEP : positive := minimum(SHIFT_STEP, ALU_WIDTH);
  subtype  slice_t   is std_logic_vector(ALU_WIDTH-1 downto 0);

  -- Slice idx of v
  function slice_of(v : std_logic_vector(31 downto 0); idx : natural) return slice_t is
  begin
    for i in 0 to NB_SLICES-1 loop
      if i = idx then
        return v(ALU_WIDTH*i+ALU_WIDTH-1 downto ALU_WIDTH*i);
      end if;
    end loop;
    return v(ALU_WIDTH-1 downto 0);
  end function;

  -- v with its high slice replaced by top : the result of an operation when
  -- its last slice is computed (the other slices are already in v)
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
                   S_EXECUTE,
                   S_MEMORY, 
                   S_WRITEBACK,
                   S_TRAP,
                   S_DEBUG);
                   
  signal state_r                    : state_t;
  signal state_r_next               : state_t;

  signal state_is_reset             : std_logic;
  signal state_is_fetch_decode      : std_logic;
  signal inst_ready                 : std_logic; -- S_FETCH_DECODE, the instruction arrives
  signal state_is_execute           : std_logic;
  signal state_is_memory            : std_logic;
  signal state_is_writeback         : std_logic;
  signal state_is_trap              : std_logic;
  signal state_next_is_memory       : std_logic;

  -- CPU State
  signal pc_r_next                  : std_logic_vector(31 downto 0);
  signal pc_r_we                    : std_logic;
  signal pc_r                       : std_logic_vector(31 downto 0);

  signal branch_taken               : std_logic;
  signal branch_taken_r_we          : std_logic;
  signal branch_taken_r             : std_logic;

  -- Current Instruction
  signal inst_r                     : std_logic_vector(31 downto 0);

  signal imem_ini                   : imem_ini_t;
  signal imem_tgt                   : imem_tgt_t;
  signal imem_valid                 : std_logic;
  signal imem_addr                  : std_logic_vector(31 downto 0);
  signal imem_ready                 : std_logic;
  signal imem_rdata                 : std_logic_vector(31 downto 0);

  -- Internal
  signal dmem_valid                 : std_logic;
  signal dmem_ready                 : std_logic;
  signal dmem_be                    : std_logic_vector(3 downto 0);
  signal dmem_addr                  : std_logic_vector(31 downto 0);
  signal dmem_rdata_r               : std_logic_vector(31 downto 0);
  signal dmem_ini                   : dmem_ini_t;
  signal dmem_tgt                   : dmem_tgt_t;

  -- Intermediate register for ALU result to be used across FSM cycles.
  signal alu_res_r_we               : std_logic;
  signal alu_res_r                  : std_logic_vector(31 downto 0);
  signal alu_res_full               : std_logic_vector(31 downto 0); -- Result of the instruction, last slice of S_EXECUTE

  -- Slice computed in this cycle : 0 (low) to NB_SLICES-1, from the high one
  -- for SRL / SRA. slice_r counts the cycles of S_EXECUTE and S_WRITEBACK.
  signal slice_r                    : natural range 0 to NB_SLICES-1;
  signal slice_idx                  : natural range 0 to NB_SLICES-1;
  signal slice_first                : std_logic;
  signal slice_last                 : std_logic;
  signal execute_last               : std_logic; -- Last cycle of S_EXECUTE (of its last shift pass)
  signal writeback_last             : std_logic; -- Last cycle of S_WRITEBACK : the effects of the instruction

  -- ALU operation and flag signals. These control the ALU's function and capture its status.
  signal alu_src_a                  : std_logic_vector(31 downto 0);
  signal alu_src_b                  : std_logic_vector(31 downto 0);
  signal alu_op                     : alu_op_t;
  signal alu_a                      : slice_t;
  signal alu_b                      : slice_t;
  signal alu_res                    : slice_t;
  signal alu_carry                  : std_logic;
  signal alu_cout                   : std_logic;  -- Carry to the next slice
  signal alu_cout_r                 : std_logic;
  signal alu_link                   : std_logic_vector(C_SHIFT_STEP-1 downto 0); -- Bits shifted to the next slice
  signal alu_link_r                 : std_logic_vector(C_SHIFT_STEP-1 downto 0);
  signal alu_zero_all               : std_logic;  -- Every slice of the result is zero
  signal alu_zero_r                 : std_logic;
  signal alu_is_slt                 : std_logic;
  signal alu_is_shift_right         : std_logic;
  signal alu_shamt                  : std_logic_vector(shamt_width(C_SHIFT_STEP)-1 downto 0);  -- Shift amount of this cycle
  signal alu_is_shift               : std_logic;
  signal shift_busy                 : std_logic;  -- The shift goes on : S_EXECUTE again
  signal alu_zero                   : std_logic;
  signal alu_sign                   : std_logic;

  -- Report structure for logging
  signal pending_report_r           : inst_t;

  -- Control signals decoded from the current instruction
  signal dec_imm_i                  : std_logic_vector(31 downto 0);
  signal dec_imm_s                  : std_logic_vector(31 downto 0);
  signal dec_imm_b                  : std_logic_vector(31 downto 0);
  signal dec_imm_u                  : std_logic_vector(31 downto 0);
  signal dec_imm_j                  : std_logic_vector(31 downto 0);
  signal dec_imm_csr                : std_logic_vector(31 downto 0);
  signal dec_imm                    : std_logic_vector(31 downto 0);
  signal dec_rd_addr                : std_logic_vector(4 downto 0);
  signal dec_rs1_addr               : std_logic_vector(4 downto 0);
  signal dec_rs2_addr               : std_logic_vector(4 downto 0);
  signal dec_rd_we                  : std_logic;
  signal dec_rd_src                 : rd_src_t;
  signal dec_rs1_re                 : std_logic;
  signal dec_rs2_re                 : std_logic;
  signal dec_alu_op                 : alu_op_t;
  signal dec_alu_src_a_sel          : alu_src_a_sel_t;
  signal dec_alu_src_b_sel          : alu_src_b_sel_t;
  signal dec_dmem_req               : std_logic;
  signal dec_dmem_we                : std_logic;
  signal dec_dmem_be                : std_logic_vector(3 downto 0);
  signal dec_dmem_data_unsigned     : std_logic;
  signal dec_is_branch              : std_logic;
  signal dec_branch_use_flag_zero   : std_logic;
  signal dec_branch_use_flag_carry  : std_logic;
  signal dec_branch_use_flag_sign   : std_logic;
  signal dec_branch_flag_is_set     : std_logic;
  signal dec_pc_sel                 : std_logic_vector(1 downto 0);
  signal dec_csr_we                 : std_logic;
  signal dec_csr_re                 : std_logic;
  signal dec_csr_addr               : std_logic_vector(11 downto 0);
  signal dec_inst_type              : inst_type_t;
  signal dec_inst_is_mret           : std_logic;
  signal dec_inst_is_ebreak         : std_logic;
  signal dec_inst_is_dret           : std_logic;
  signal inst_is_mret               : std_logic;
     
  -- CSR Signals
  signal csr_we                     : std_logic; -- Write enable for CSRs

  signal csr_rdata                  : std_logic_vector(31 downto 0);
  signal csr_rdata_core             : std_logic_vector(31 downto 0);
  signal csr_mtvec                  : std_logic_vector(31 downto 0);  

  -- Trap Handling (Stubs for now)
  signal trap_valid                 : std_logic;
  signal trap                       : std_logic;
  signal trap_mirq                  : std_logic;
  signal trap_cause                 : std_logic_vector(31 downto 0);
  signal trap_pc                    : std_logic_vector(31 downto 0);

  -- Mux selection signals for ALU inputs, determined by the FSM state or decoder.
  signal alu_src_a_sel              : alu_src_a_sel_t;
  signal alu_src_b_sel              : alu_src_b_sel_t;
  signal rs_re                      : std_logic;                     -- Register file : one read port
  signal rs_addr                    : std_logic_vector(4 downto 0);
  signal rs_val                     : std_logic_vector(31 downto 0); -- rs1 in S_FETCH_DECODE, rs2 after it
  -- synthesis translate_off
  signal rs1_report_r               : std_logic_vector(31 downto 0); -- Simulation trace only
  signal pc_report_r                : std_logic_vector(31 downto 0); -- Simulation trace only (pc_r gets pc + 4 slice by slice)
  -- synthesis translate_on
  signal regfile_rd_we              : std_logic; -- Combined RF write enable
  signal regfile_rd_wdata           : std_logic_vector(31 downto 0); -- Data to write back

  -- Next PC of the instruction (without debug)
  signal pc_next                    : std_logic_vector(31 downto 0);
  signal pc_wb                      : std_logic_vector(31 downto 0); -- Result of S_WRITEBACK (last slice) : pc + 4, or the target of a taken branch

  -- Debug
  signal dbg_debug_mode             : std_logic; -- Hart in debug mode
  signal dbg_irq_mask               : std_logic; -- Interrupts masked
  signal dbg_exception              : std_logic; -- EXECUTE : breakpoint exception
  signal dbg_trap_bkpt              : std_logic; -- TRAP    : the trap is a breakpoint
  signal dbg_pc_we                  : std_logic; -- pc <= dbg_pc : debug mode entry / exit
  signal dbg_pc                     : std_logic_vector(31 downto 0);
  signal dbg_csr_rdata              : std_logic_vector(31 downto 0);

begin

  --------------------------------------------------------------------
  -- Instruction Fetch Module
  -- Encapsulates the complexity of the instruction bus handshake.
  --------------------------------------------------------------------
  inst_fetch : entity asylum.WardRV_fsm_fetch
  port map (
    clk_i        => clk_i,
    arst_b_i     => arst_b_i,
    
    -- Control/Status
    imem_valid_i => imem_valid,
    pc_i         => imem_addr,
    imem_ready_o => imem_ready,
    inst_r_o     => inst_r,

    -- Physical Interface
    imem_ini_o   => imem_ini,
    imem_tgt_i   => imem_tgt
  );

  -- The request (imem_valid, FSM process) goes out in the cycle before
  -- S_FETCH_DECODE, at the address that the pc gets at the end of this cycle
  -- (S_WRITEBACK : next pc, S_TRAP : mtvec), and is held in S_FETCH_DECODE
  -- until the instruction is ready. The instruction memory is synchronous
  -- (the instruction comes one cycle after the request at the earliest) :
  -- rs1 is read from the instruction that arrives. A debug mode entry / exit changes the pc and
  -- the debug mode at once : the request waits for S_DEBUG (the debug mode
  -- selects the memory).
  imem_addr  <= pc_r_next when pc_r_we = '1' else pc_r;
  imem_rdata <= inst_r;
  
  --------------------------------------------------------------------
  -- Decoder Instance
  -- This is a purely combinatorial block that interprets the fetched instruction
  -- and generates all necessary control signals and immediate values for the datapath.
  --------------------------------------------------------------------
  inst_decode : entity asylum.WardRV_fsm_decode
  generic map (
    ZICSR                    => ZICSR
  )
  port map (
    inst_i                   => inst_r,
    imm_i_o                  => dec_imm_i,
    imm_s_o                  => dec_imm_s,
    imm_b_o                  => dec_imm_b,
    imm_u_o                  => dec_imm_u,
    imm_j_o                  => dec_imm_j,
    imm_csr_o                => dec_imm_csr,
    imm_o                    => dec_imm,
    rd_addr_o                => dec_rd_addr,
    rs1_addr_o               => dec_rs1_addr,
    rs2_addr_o               => dec_rs2_addr,
    rd_we_o                  => dec_rd_we,
    rd_src_o                 => dec_rd_src,
    rs1_re_o                 => dec_rs1_re,
    rs2_re_o                 => dec_rs2_re,
    alu_op_o                 => dec_alu_op,
    alu_src_a_sel_o          => dec_alu_src_a_sel,
    alu_src_b_sel_o          => dec_alu_src_b_sel,
    mem_req_o                => dec_dmem_req,
    mem_we_o                 => dec_dmem_we,
    mem_be_o                 => dec_dmem_be,
    mem_data_unsigned_o      => dec_dmem_data_unsigned,
    is_branch_o              => dec_is_branch,
    branch_use_flag_zero_o   => dec_branch_use_flag_zero,
    branch_use_flag_carry_o  => dec_branch_use_flag_carry,
    branch_use_flag_sign_o   => dec_branch_use_flag_sign,
    branch_flag_is_set_o     => dec_branch_flag_is_set,
    pc_sel_o                 => dec_pc_sel,
    csr_we_o                 => dec_csr_we,
    csr_re_o                 => dec_csr_re,
    csr_addr_o               => dec_csr_addr,
    inst_is_mret_o           => dec_inst_is_mret,
    inst_is_ebreak_o         => dec_inst_is_ebreak,
    inst_is_dret_o           => dec_inst_is_dret,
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
    csr_mtvec      <= (others => '0');
    trap_mirq      <= '0';
  end generate gen_zicsr_b;

  gen_zicsr : if ZICSR
  generate
    csr_inst : entity asylum.WardRV_fsm_csr
    generic map (
      HARTID              => HARTID,
      RV32E               => RV32E
    )
    port map (
      clk_i               => clk_i,
      arst_b_i            => arst_b_i,
      csr_addr_i          => dec_csr_addr,
      csr_we_i            => csr_we,
      csr_re_i            => dec_csr_re,
      csr_wdata_i         => alu_res_r,
      csr_rdata_o         => csr_rdata_core,

      csr_mtvec_o         => csr_mtvec,

      trap_i              => trap,
      trap_cause_i        => trap_cause,
      trap_pc_i           => trap_pc,
  
      inst_is_mret_i      => inst_is_mret,
    
      meip_i              => meip_i,
      trap_mirq_o         => trap_mirq
      );
  end generate gen_zicsr;

  -- The debug unit reads and writes its CSRs (dcsr, dpc, dscratch0) with CSR
  -- instructions, the breakpoint exception writes mepc and mcause
  assert ZICSR or not (DEBUG_ENABLE or EBREAK_EXCEPTION)
    report "WardRV_fsm : DEBUG_ENABLE and EBREAK_EXCEPTION need ZICSR"
    severity failure;

  -- Debug CSRs : 0 when not implemented
  csr_rdata             <= csr_rdata_core or dbg_csr_rdata;

  --------------------------------------------------------------------
  -- Trap
  --------------------------------------------------------------------
  -- Interrupt taken at the end of WRITEBACK (masked in debug mode). The
  -- breakpoint exception of the debug unit goes to S_TRAP from S_EXECUTE.
  trap_valid <= trap_mirq and not dbg_irq_mask;
  trap       <= state_is_trap;
  trap_cause <= x"00000003" when dbg_trap_bkpt = '1' else -- Breakpoint
                x"8000000B";                              -- External Interrupt
  trap_pc    <= pc_r       ;--when trap_mirq = '1' else (others => '0');

  --------------------------------------------------------------------
  -- Register File Instance
  --------------------------------------------------------------------

  -- We only perform a Write Back to the Register File if the FSM is in the 
  -- WRITEBACK state AND the instruction actually targets a destination register.
  regfile_rd_we    <= dec_rd_we and writeback_last;

  -- Writeback data multiplexer: 
  -- selects between the ALU result, memory data or the link address (PC+4).
  regfile_rd_wdata <= dmem_rdata_r when dec_rd_src = RD_SRC_MEM      else
                      pc_wb        when dec_rd_src = RD_SRC_PC_PLUS4 else -- PC + 4 (S_WRITEBACK of JAL / JALR)
                      csr_rdata    when dec_rd_src = RD_SRC_CSR      else
                      alu_res_r; --when dec_rd_src = RD_SRC_ALU      else
                      
  -- One read port : rs1 when the instruction arrives (S_FETCH_DECODE, from
  -- the memory : inst_r is written at the end of this cycle, kept in
  -- alu_res_r), rs2 after it (S_EXECUTE, and the data of a store in S_MEMORY)
  inst_ready       <= state_is_fetch_decode and imem_ready;
  rs_re            <= reads_rs1(imem_tgt.inst, ZICSR) and imem_ready when state_is_fetch_decode = '1' else dec_rs2_re;
  rs_addr          <= imem_tgt.inst(19 downto 15)                   when state_is_fetch_decode = '1' else dec_rs2_addr;

  inst_regfile : entity asylum.WardRV_fsm_regfile
  generic map (
    RV32E       => RV32E
  )
  port map (
    clk_i       => clk_i,
    arst_b_i    => arst_b_i,
    rs_re_i     => rs_re,
    rs_addr_i   => rs_addr,
    rs_rdata_o  => rs_val,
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

    case state_r is
      -- Writeback : ALU computes the next pc, every result of the instruction
      -- is already in alu_res_r. PC + 4 (also the link address of JAL /
      -- JALR), or pc + immediate for a taken branch (no link to write)
      when S_WRITEBACK =>
        if dec_is_branch = '1' and branch_taken_r = '1'
        then
          alu_op        <= dec_alu_op;          -- ALU_ADD, ALU_SRC_A_PC, ALU_SRC_B_IMM
          alu_src_a_sel <= dec_alu_src_a_sel;
          alu_src_b_sel <= dec_alu_src_b_sel;
        else
          alu_op        <= ALU_ADD;
          alu_src_a_sel <= ALU_SRC_A_PC;
          alu_src_b_sel <= ALU_SRC_B_IMM_4;
        end if;

      -- Execute of a branch : ALU is used as a comparator (RS1 - RS2), the
      -- target (pc + immediate) is computed in S_WRITEBACK
      when S_EXECUTE =>
        if dec_is_branch = '1'
        then
          alu_op        <= ALU_SUB;
          alu_src_a_sel <= ALU_SRC_A_RS1;
          alu_src_b_sel <= ALU_SRC_B_RS2;
        else
          alu_op        <= dec_alu_op;
          alu_src_a_sel <= dec_alu_src_a_sel;
          alu_src_b_sel <= dec_alu_src_b_sel;
        end if;

      -- Normal Execution (S_FETCH_DECODE, S_MEMORY): ALU sources and operation determined by instruction type
      when others => 
        alu_op        <= dec_alu_op;
        alu_src_a_sel <= dec_alu_src_a_sel;
        alu_src_b_sel <= dec_alu_src_b_sel;

    end case;
  end process;

  --------------------------------------------------------------------
  -- ALU Instance
  -- Connects selected sources to the ALU component.
  --------------------------------------------------------------------
  alu_src_a <= pc_r          when alu_src_a_sel = ALU_SRC_A_PC    else 
               dec_imm_csr   when alu_src_a_sel = ALU_SRC_A_IMM_CSR else
               alu_res_r;  --when alu_src_a_sel = ALU_SRC_A_RS1 : rs1, read in S_FETCH_DECODE

  alu_src_b <= dec_imm       when alu_src_b_sel = ALU_SRC_B_IMM   else
               C_IMM_4       when alu_src_b_sel = ALU_SRC_B_IMM_4 else
               csr_rdata     when alu_src_b_sel = ALU_SRC_B_CSR   else
               rs_val;     --when alu_src_b_sel = ALU_SRC_B_RS2
               
  --------------------------------------------------------------------
  -- ALU slices : with ALU_WIDTH < 32, the ALU computes one slice of
  -- ALU_WIDTH bits per cycle, S_EXECUTE and S_WRITEBACK last NB_SLICES
  -- cycles. The slices go from the low one to the high one
  -- (carry), from the high one for SRL / SRA (bits shifted in from above).
  -- The carry, the bits shifted out and the zero flag of a slice are kept
  -- for the next one. The flags of the last (high) slice decide a branch.
  --------------------------------------------------------------------
  alu_is_shift_right <= '1' when alu_op = ALU_SRL or alu_op = ALU_SRA else '0';
  alu_is_slt         <= '1' when alu_op = ALU_SLT or alu_op = ALU_SLTU else '0';

  slice_idx      <= NB_SLICES-1 - slice_r when alu_is_shift_right = '1' else slice_r;
  slice_first    <= '1' when slice_r = 0           else '0';
  slice_last     <= '1' when slice_r = NB_SLICES-1 else '0';
  execute_last   <= state_is_execute   and slice_last;
  writeback_last <= state_is_writeback and slice_last;

  alu_a          <= slice_of(alu_src_a, slice_idx);
  alu_b          <= slice_of(alu_src_b, slice_idx);
  alu_zero_all   <= alu_zero and (alu_zero_r or slice_first);

  gen_slices_1 : if NB_SLICES = 1
  generate
    slice_r    <= 0;
    alu_cout_r <= '0';
    alu_link_r <= (others => '0');
    alu_zero_r <= '1';
  end generate gen_slices_1;

  gen_slices_n : if NB_SLICES > 1
  generate
    process(clk_i, arst_b_i)
    begin
      if arst_b_i = '0' then
        slice_r    <= 0;
        alu_cout_r <= '0';
        alu_link_r <= (others => '0');
        alu_zero_r <= '0';
      elsif rising_edge(clk_i) then
        if state_is_execute = '1' or state_is_writeback = '1' then
          slice_r <= (slice_r + 1) mod NB_SLICES;  -- The state changes after the last slice
        else
          slice_r <= 0;
        end if;
        alu_cout_r <= alu_cout;
        alu_link_r <= alu_link;
        alu_zero_r <= alu_zero_all;
      end if;
    end process;
  end generate gen_slices_n;

  -- 8 : data accesses byte by byte, no bridge to the SBI bus ; 32 : one cycle
  assert ALU_WIDTH = 8 or ALU_WIDTH = 32
    report "WardRV_fsm : ALU_WIDTH must be 8 or 32"
    severity failure;

  inst_alu : entity asylum.WardRV_fsm_alu
  generic map (
    ALU_WIDTH  => ALU_WIDTH,
    SHIFT_STEP => C_SHIFT_STEP
  )
  port map (
    src_a_i => alu_a,
    src_b_i => alu_b,
    shamt_i => alu_shamt,
    op_i    => alu_op,
    first_i => slice_first,
    cin_i   => alu_cout_r,
    link_i  => alu_link_r,
    cout_o  => alu_cout,
    link_o  => alu_link,
    res_o   => alu_res,
    carry_o => alu_carry,
    zero_o  => alu_zero,
    sign_o  => alu_sign
  );

  --------------------------------------------------------------------
  -- Shifts : at most SHIFT_STEP bits per pass (one pass : the NB_SLICES
  -- slices). Source (rs1) and result are in alu_res_r, so S_EXECUTE repeats
  -- until the whole amount is shifted ; one pass with SHIFT_STEP = 32 (the
  -- barrel shifter).
  --------------------------------------------------------------------
  alu_is_shift <= '1' when alu_op = ALU_SLL or alu_op = ALU_SRL or alu_op = ALU_SRA else '0';

  gen_shift_1cycle : if C_SHIFT_STEP = 32
  generate
    alu_shamt  <= alu_src_b(4 downto 0);
    shift_busy <= '0';
  end generate gen_shift_1cycle;

  gen_shift_ncycles : if C_SHIFT_STEP < 32
  generate
    signal shift_rem   : unsigned(4 downto 0);  -- Bits left to shift (this cycle included)
    signal shift_rem_r : unsigned(4 downto 0);
    signal shift_run_r : std_logic;             -- Second cycle of S_EXECUTE or after
  begin
    shift_rem  <= shift_rem_r when shift_run_r = '1' else unsigned(alu_src_b(4 downto 0));
    -- min(shift_rem, SHIFT_STEP)
    alu_shamt  <= std_logic_vector(resize(shift_rem, alu_shamt'length)) when shift_rem <= C_SHIFT_STEP else
                  std_logic_vector(to_unsigned(C_SHIFT_STEP, alu_shamt'length));
    shift_busy <= state_is_execute and alu_is_shift when shift_rem > C_SHIFT_STEP else '0';

    process(clk_i, arst_b_i)
    begin
      if arst_b_i = '0' then
        shift_rem_r <= (others => '0');
        shift_run_r <= '0';
      elsif rising_edge(clk_i) then
        if slice_last = '1' then  -- End of a pass
          shift_rem_r <= shift_rem - resize(unsigned(alu_shamt), 5);
          shift_run_r <= shift_busy;
        end if;
      end if;
    end process;
  end generate gen_shift_ncycles;

  assert SHIFT_STEP = 1 or SHIFT_STEP = 2 or SHIFT_STEP = 4 or SHIFT_STEP = 8 or SHIFT_STEP = 16 or SHIFT_STEP = 32
    report "WardRV_fsm : SHIFT_STEP must be 1, 2, 4, 8, 16 or 32"
    severity failure;

  -- alu_res_r holds rs1 from S_FETCH_DECODE to S_EXECUTE (source A of the ALU),
  -- then the ALU result across multiple FSM cycles. For example, a memory
  -- address calculated in S_EXECUTE needs to be held until S_MEMORY, a jump
  -- target until S_WRITEBACK. Each cycle writes its slice ;
  -- SLT / SLTU : the comparison is known with the last (high) slice, its
  -- result goes to bit 0.
  alu_res_r_we <= inst_ready or state_is_execute;
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      alu_res_r <= (others => '0');
      elsif rising_edge(clk_i)
    then
      if (alu_res_r_we = '1')
      then
        if state_is_fetch_decode = '1'
        then
          alu_res_r <= rs_val;  -- rs1
        elsif NB_SLICES > 1 and alu_is_slt = '1' and slice_last = '1'
        then
          alu_res_r <= (0 => alu_res(0), others => '0');
        else
          for i in 0 to NB_SLICES-1 loop
            if i = slice_idx then
              alu_res_r(ALU_WIDTH*i+ALU_WIDTH-1 downto ALU_WIDTH*i) <= alu_res;
            end if;
          end loop;
        end if;
      end if;
    end if;
  end process;  
  -- Note: the other ALU uses are consumed at once (PC + 4 in S_WRITEBACK,
  -- written slice by slice in pc_r, comparison of a branch in S_EXECUTE).

  alu_res_full <= with_top(alu_res_r, alu_res);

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
    addr_i              => alu_res_r,
    wdata_i             => rs_val,  -- rs2 (S_MEMORY)
    we_i                => dec_dmem_we,
    be_i                => dec_dmem_be,
    data_unsigned_i     => dec_dmem_data_unsigned,
    
    dmem_ready_o        => dmem_ready,
    dmem_rdata_r_o      => dmem_rdata_r,
    
    dmem_ini_o          => dmem_ini,
    dmem_tgt_i          => dmem_tgt
  );

  dmem_valid <= state_next_is_memory;
  dmem_addr  <= dmem_ini.addr;
  dmem_be    <= dmem_ini.be;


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
    TRIGGER_RANGE_ENABLE => TRIGGER_RANGE_ENABLE
  )
  port map (
    clk_i                => clk_i,
    arst_b_i             => arst_b_i,
    state_is_reset_i     => state_is_reset,
    state_is_execute_i   => execute_last,
    state_is_writeback_i => writeback_last,
    state_is_trap_i      => state_is_trap,
    pc_i                 => pc_r,
    pc_next_i            => pc_next,
    inst_is_ebreak_i     => dec_inst_is_ebreak,
    inst_is_dret_i       => dec_inst_is_dret,
    mem_req_i            => dec_dmem_req,
    mem_we_i             => dec_dmem_we,
    mem_addr_i           => alu_res_full,
    irq_i                => trap_valid,
    csr_addr_i           => dec_csr_addr,
    csr_we_i             => csr_we,
    csr_wdata_i          => alu_res_r,
    csr_rdata_o          => dbg_csr_rdata,
    dbg_hart_req_i       => dbg_hart_req_i,
    debug_mode_o         => dbg_debug_mode,
    irq_mask_o           => dbg_irq_mask,
    exception_o          => dbg_exception,
    trap_bkpt_o          => dbg_trap_bkpt,
    pc_we_o              => dbg_pc_we,
    pc_o                 => dbg_pc
  );

  inst_debug_bus : entity asylum.WardRV_fsm_debug_bus
  generic map (
    DEBUG_ENABLE         => DEBUG_ENABLE
  )
  port map (
    debug_mode_i         => dbg_debug_mode,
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

  -- Evaluate if a branch should be taken based on ALU flags (zero, carry, sign)
  -- and the decoded branch condition from the instruction.
  branch_taken <= '1' when(((alu_zero_all and dec_branch_use_flag_zero ) or
                            (alu_carry and dec_branch_use_flag_carry ) or
                            (alu_sign  and dec_branch_use_flag_sign  )) = dec_branch_flag_is_set)                
                   else '0';
  -- Next PC Mux: jump target (S_EXECUTE), or the result of S_WRITEBACK :
  -- pc + 4, or the target of a taken branch
  pc_next      <= csr_mtvec                     when trap = '1' else
                  csr_rdata                     when (dec_pc_sel = PC_SEL_XEPC) else
                  alu_res_r(31 downto 2) & "00" when (dec_pc_sel = PC_SEL_JUMP) else
                  pc_wb(31 downto 2) & "00";

  -- Result of S_WRITEBACK : the slices of pc_r already written, and the last one
  pc_wb        <= with_top(pc_r, alu_res);

  -- Debug : debug mode entry (0xFFFF_F800) or exit (dpc)
  pc_r_next    <= dbg_pc when dbg_pc_we = '1' else
                  pc_next;

  branch_taken_r_we <= execute_last and dec_is_branch; -- The comparison of a branch is done in S_EXECUTE (rs1 in alu_res_r, rs2 on the read port)
  pc_r_we           <= writeback_last or state_is_trap or dbg_pc_we; -- We update the PC at the end of the WRITEBACK stage, so it's ready for the next instruction.


  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      pc_r           <= RESET_ADDR;
      branch_taken_r <= '0';
    elsif rising_edge(clk_i)
    then
      if (branch_taken_r_we = '1')
      then
        branch_taken_r <= branch_taken;
      end if;

      if (pc_r_we = '1')
      then
        pc_r <= pc_r_next;
      elsif NB_SLICES > 1 and state_is_writeback = '1'
      then
        -- ALU_WIDTH < 32 : pc + 4, one slice per cycle of S_WRITEBACK
        for i in 0 to NB_SLICES-1 loop
          if i = slice_r then
            pc_r(ALU_WIDTH*i+ALU_WIDTH-1 downto ALU_WIDTH*i) <= alu_res;
          end if;
        end loop;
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
  state_is_execute         <= '1' when state_r = S_EXECUTE          else '0';
  state_is_memory          <= '1' when state_r = S_MEMORY           else '0';
  state_is_writeback       <= '1' when state_r = S_WRITEBACK        else '0';
  state_is_trap            <= '1' when state_r = S_TRAP             else '0';

  state_next_is_memory     <= '1' when state_r_next = S_MEMORY      else '0';

  -- State Transition Logic: Defines how the FSM moves from one state to another.
  -- Each state's transition depends on the instruction type and external ready signals.
  process(all)
  begin
    state_r_next <= state_r;
    -- Instruction request : in S_FETCH_DECODE and in the cycle before it (it
    -- never depends on imem_ready)
    imem_valid   <= '0';

    case state_r is
      -- Reset state: Initialize PC and transition to Fetch
      when S_RESET =>
        state_r_next <= S_FETCH_DECODE;
        imem_valid   <= '1';

      -- S_FETCH_DECODE: wait for the instruction (requested in the previous
      -- cycle). When it arrives, rs1 is read (kept in alu_res_r) and the
      -- instruction is written in inst_r : S_EXECUTE.
      when S_FETCH_DECODE =>
        imem_valid   <= '1';
        if imem_ready = '1' then
          state_r_next <= S_EXECUTE;
        end if;

      when S_EXECUTE =>
          -- ALU_WIDTH < 32 : one cycle per slice, the last one decides
          if slice_last = '0' then
              state_r_next <= S_EXECUTE;
          -- Debug : the instruction is abandoned, trap (breakpoint exception)
          -- or debug mode entry / exit (pc <= dbg_pc)
          elsif dbg_exception = '1' then
              state_r_next <= S_TRAP;
          elsif dbg_pc_we = '1' then
              state_r_next <= S_DEBUG;
          -- A shift of more than SHIFT_STEP bits : S_EXECUTE again
          elsif shift_busy = '1' then
              state_r_next <= S_EXECUTE;
          -- Fork the execution flow based on instruction requirements
          -- (a branch : its target is computed in S_WRITEBACK)
          elsif dec_dmem_req = '1' then
              state_r_next <= S_MEMORY;
          else
              state_r_next <= S_WRITEBACK;
          end if;

      -- S_MEMORY: Request data from memory (load/store). Wait for memory ready.
      when S_MEMORY =>
        if dmem_ready = '1' then
          state_r_next <= S_WRITEBACK;
        end if;

      -- S_WRITEBACK: Write result to register file and update PC. Transitions back to S_FETCH_DECODE.
      when S_WRITEBACK =>
        if slice_last = '0' then
          state_r_next <= S_WRITEBACK;
        elsif trap_valid = '1' then
          state_r_next <= S_TRAP;
        else
          state_r_next <= S_FETCH_DECODE;
          imem_valid   <= '1';
        end if;
      when S_TRAP =>
        state_r_next <= S_FETCH_DECODE;
        imem_valid   <= '1';

      -- S_DEBUG: after a debug mode entry / exit (rare), the instruction
      -- request goes out with the new pc and the new debug mode
      when S_DEBUG =>
        state_r_next <= S_FETCH_DECODE;
        imem_valid   <= '1';

      when others =>
    end case;

    -- Debug mode entry / exit at the end of S_RESET, S_WRITEBACK or S_TRAP
    -- (pc <= dbg_pc) : S_DEBUG (S_EXECUTE goes there as well)
    if dbg_pc_we = '1' then
      state_r_next <= S_DEBUG;
      imem_valid   <= '0';
    end if;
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

  -- rs1 and pc of the instruction for the report (alu_res_r holds the
  -- result in S_WRITEBACK, pc_r gets pc + 4 slice by slice)
  process(clk_i)
  begin
    if rising_edge(clk_i) and inst_ready = '1'
    then
      rs1_report_r <= rs_val;
      pc_report_r  <= pc_r;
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
            if slice_last = '1' then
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
              v_report.op2       := to_bitvector(rs_val);
              v_report.mem_addr  := to_bitvector(dmem_ini.addr   );
              v_report.mem_be    := to_bitvector(dmem_ini.be     );
              v_report.mem_rdata := to_bitvector(dmem_rdata_r);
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