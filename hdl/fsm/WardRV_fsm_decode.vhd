-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : WardRV_fsm_decode.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: 
-- This module implements the instruction decoder for the multi-cycle FSM unit.
-- It extracts opcodes, register addresses, and immediate values, and 
-- generates the control signals for the datapath and ALU.
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-04-06  1.0      mrosiere Created
-- 2026-10-05  1.1      mrosiere CSRRC / CSRRCI use ALU_CLR (csr and not rs1/zimm)
-- 2026-11-17  1.2      mrosiere Decode EBREAK and DRET (debug)
-- 2026-11-20  1.3      mrosiere imm_o : the immediate of the instruction (one
--                               ALU source for every format)
-- 2026-12-18  1.4      mrosiere Generic ZICSR : CSR instructions and MRET are NOPs
-- 2026-12-19  1.5      mrosiere rs1_re_o : function reads_rs1
-- 2026-12-19  1.6      mrosiere Decode ECALL (environment call exception, with
--                               Zicsr ; a NOP without)
-- 2026-12-19  1.7      mrosiere illegal_o (is_illegal of WardRV_decode_pkg)
-- 2026-12-20  1.8      mrosiere Generic ZMMUL : MUL, MULH, MULHSU, MULHU
--                               (muldiv_o, muldiv_op_o)
-- 2026-12-20  1.9      mrosiere Generic M : DIV, DIVU, REM, REMU (and the
--                               multiplications)
-- 2026-12-20  1.10     mrosiere MRET : 0 + mepc by the ALU (source B CSR),
--                               then the jump target (PC_SEL_JUMP)
-- 2026-12-21  1.11     mrosiere Registered outputs : the instruction that
--                               arrives is decoded in S_FETCH_DECODE (load_i),
--                               S_EXECUTE starts from registers ; CSRRW /
--                               CSRRWI : source B the immediate 0, not rs2
--                               (not read : rs2_r holds an older value)
--                               csr_addr_in_o : CSR of the instruction that
--                               arrives (read in S_FETCH_DECODE), csr_read_in_o
--                               (it uses the value of the CSR)
--                               Branch : operation of S_EXECUTE (ALU_SUB, rs1,
--                               rs2), the target is computed in S_BRANCH
-- 2026-12-21  1.12     mrosiere csr_access_in_o (the instruction that arrives
--                               reads or writes a CSR : the FSM reads it in
--                               S_CSR) replaces csr_addr_in_o, csr_read_in_o
-- 2026-12-22  1.17     mrosiere alu_muldiv_i : the ALU control registers also
--                               hold the operations of a multiplication /
--                               division
-- 2026-12-22  1.16     mrosiere CSR instruction : imm_o holds bits 31..12 of the
--                               instruction (address of the CSR, zimm ; MRET :
--                               the address of mepc) : csr_addr_o, imm_csr_o
--                               removed ; csr_imm_o (the operand is zimm),
--                               alu_res_we_o (0 for CSRRW / CSRRWI : the new
--                               value is the operand, no ALU operation)
-- 2026-12-21  1.15     mrosiere alu_inv_a_o, alu_inv_b_o (was alu_sub_o) :
--                               inversions of the sources of the ALU ; CSRRC /
--                               CSRRCI : ALU_AND with the source A inverted
--                               (ALU_CLR removed)
-- 2026-12-21  1.14     mrosiere SLT, SLTU, SLTI, SLTIU : the comparison of BLT /
--                               BLTU (ALU_SUB, flag), its result written to rd
--                               (RD_SRC_CMP) ; a load : RD_SRC_ALU
-- 2026-12-21  1.13     mrosiere The ALU control registers hold the controls of
--                               the cycle : pc + 4 (alu_pc_seq_i), the
--                               instruction (load_i), the target of a branch
--                               (alu_branch_i) ; alu_sub_o
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.RV_pkg.all;
use     asylum.WardRV_stats_pkg.all;
use     asylum.WardRV_decode_pkg.all;
use     asylum.WardRV_fsm_alu_pkg.all;

entity WardRV_fsm_decode is
  generic (
    ZICSR                    : boolean := true;  -- CSR instructions (else NOPs)
    ZMMUL                    : boolean := false; -- Multiplications (else illegal)
    M                        : boolean := false  -- Multiplications and divisions (else illegal)
  );
  port (
    clk_i                    : in  std_logic;
    arst_b_i                 : in  std_logic;
    load_i                   : in  std_logic;   -- The instruction arrives : the outputs take its decoding
    inst_i                   : in  std_logic_vector(31 downto 0); -- The instruction that arrives
    -- Immediates       
    imm_i_o                  : out std_logic_vector(31 downto 0);
    imm_s_o                  : out std_logic_vector(31 downto 0);
    imm_b_o                  : out std_logic_vector(31 downto 0);
    imm_u_o                  : out std_logic_vector(31 downto 0);
    imm_j_o                  : out std_logic_vector(31 downto 0);
    imm_o                    : out std_logic_vector(31 downto 0); -- Immediate of the instruction (CSR instruction : bits 31..12 of the instruction, the address of the CSR and zimm ; MRET : the address of mepc)

    -- Register File Control
    rd_addr_o                : out std_logic_vector(4 downto 0);
    rs1_addr_o               : out std_logic_vector(4 downto 0);
    rs2_addr_o               : out std_logic_vector(4 downto 0);

    rd_src_o                 : out rd_src_t;
    rd_we_o                  : out std_logic;
    rs1_re_o                 : out std_logic;
    rs2_re_o                 : out std_logic;
    -- ALU Control       
    alu_op_o                 : out alu_op_t;
    alu_src_a_sel_o          : out alu_src_a_sel_t; -- ALU_SRC_A_* : RS1 (alu_res_r), PC
    alu_src_b_sel_o          : out alu_src_b_sel_t; -- ALU_SRC_B_* : RS2, IMM (imm_o), IMM_4, CSR
    alu_inv_a_o              : out std_logic;       -- Source A of the ALU inverted (CSRRC / CSRRCI : ALU_AND, bit clear)
    alu_inv_b_o              : out std_logic;       -- Source B of the ALU inverted (ALU_SUB)
    alu_res_we_o             : out std_logic;       -- S_EXECUTE writes the result of the ALU in alu_res_r ('0' : CSRRW / CSRRWI, the new value of the CSR is the operand already there)
    alu_pc_seq_i             : in  std_logic;       -- The ALU controls become the ones of pc + 4 (the cycle before S_FETCH_DECODE)
    alu_branch_i             : in  std_logic;       -- The ALU controls become the ones of the target of a branch (end of its S_EXECUTE)
    alu_muldiv_i             : in  std_logic := '0';      -- The ALU controls become the ones of the next operation of a multiplication / division (WardRV_fsm_muldiv)
    alu_muldiv_inv_a_i       : in  std_logic := '0';      --   a sum, with the source A inverted (b - a)
    alu_muldiv_inv_b_i       : in  std_logic := '0';      --   or the source B inverted (a - b)
    alu_muldiv_a_lo_i        : in  std_logic := '0';      --   its source A : '1' alu_res_r (ALU_SRC_A_RS1), '0' ALU_SRC_A_MULDIV
    alu_muldiv_b_rs2_i       : in  std_logic := '0';      --   its source B : '1' rs2, '0' the immediate (0)
    -- Multiplication (WardRV_fsm_muldiv)
    muldiv_o                 : out std_logic; -- MUL, MULH, MULHSU, MULHU, DIV, DIVU, REM, REMU
    muldiv_op_o              : out std_logic_vector(2 downto 0); -- funct3 : F3_MUL ...
    -- Memory Control       
    mem_req_o                : out std_logic;
    mem_we_o                 : out std_logic;
    mem_be_o                 : out std_logic_vector(3 downto 0);
    mem_data_unsigned_o      : out std_logic; -- 0 for signed (LB, LH), 1 for unsigned (LBU, LHU)
    -- Control Flow
    is_branch_o              : out std_logic;
    branch_use_flag_equal_o   : out std_logic;
    branch_use_flag_carry_o  : out std_logic;
    branch_use_flag_sign_o   : out std_logic;
    branch_flag_is_set_o     : out std_logic;
    pc_sel_o                 : out pc_sel_t;

    -- CSR Control
    csr_we_o                 : out std_logic;
    csr_re_o                 : out std_logic;
    csr_imm_o                : out std_logic;   -- CSRRWI / CSRRSI / CSRRCI : the operand is zimm (loaded in alu_res_r in S_CSR), not rs1
    csr_access_in_o          : out std_logic;   -- The instruction that arrives reads or writes a CSR (CSR instruction, MRET : mepc) : not registered, the FSM goes to S_CSR

    -- Instruction Metadata (for logging/FSM)
    inst_is_mret_o           : out std_logic;
    inst_is_ecall_o          : out std_logic;
    inst_is_ebreak_o         : out std_logic;
    inst_is_dret_o           : out std_logic;
    illegal_o                : out std_logic;   -- Not an encoding of WardRV (illegal instruction exception)
    inst_type_o              : out inst_type_t
  );
end entity WardRV_fsm_decode;

architecture behavioural of WardRV_fsm_decode is
  signal inst_bv : bit_vector(31 downto 0);
  alias opcode   : bit_vector(6 downto 0) is inst_bv(6 downto 0);
  alias funct3   : bit_vector(2 downto 0) is inst_bv(14 downto 12);
  alias funct7   : bit_vector(6 downto 0) is inst_bv(31 downto 25);
  alias rd_addr  : std_logic_vector(4 downto 0) is inst_i(11 downto 7);
  alias rs1_addr : std_logic_vector(4 downto 0) is inst_i(19 downto 15);
  alias rs2_addr : std_logic_vector(4 downto 0) is inst_i(24 downto 20);

  signal imm_i   : std_logic_vector(31 downto 0);
  signal imm_s   : std_logic_vector(31 downto 0);
  signal imm_b   : std_logic_vector(31 downto 0);
  signal imm_u   : std_logic_vector(31 downto 0);
  signal imm_j   : std_logic_vector(31 downto 0);

  -- Decoding of the instruction that arrives (registered in the outputs)
  signal imm_i_c                  : std_logic_vector(31 downto 0);
  signal imm_s_c                  : std_logic_vector(31 downto 0);
  signal imm_b_c                  : std_logic_vector(31 downto 0);
  signal imm_u_c                  : std_logic_vector(31 downto 0);
  signal imm_j_c                  : std_logic_vector(31 downto 0);
  signal imm_c                    : std_logic_vector(31 downto 0);
  signal rd_addr_c                : std_logic_vector(4 downto 0);
  signal rs1_addr_c               : std_logic_vector(4 downto 0);
  signal rs2_addr_c               : std_logic_vector(4 downto 0);
  signal rd_src_c                 : rd_src_t;
  signal rd_we_c                  : std_logic;
  signal rs1_re_c                 : std_logic;
  signal rs2_re_c                 : std_logic;
  signal alu_op_c                 : alu_op_t;
  signal alu_src_a_sel_c          : alu_src_a_sel_t;
  signal alu_src_b_sel_c          : alu_src_b_sel_t;
  signal alu_inv_a_c              : std_logic;
  signal alu_res_we_c             : std_logic;
  signal csr_imm_c                : std_logic;
  signal muldiv_c                 : std_logic;
  signal muldiv_op_c              : std_logic_vector(2 downto 0);
  signal mem_req_c                : std_logic;
  signal mem_we_c                 : std_logic;
  signal mem_be_c                 : std_logic_vector(3 downto 0);
  signal mem_data_unsigned_c      : std_logic;
  signal is_branch_c              : std_logic;
  signal branch_use_flag_equal_c   : std_logic;
  signal branch_use_flag_carry_c  : std_logic;
  signal branch_use_flag_sign_c   : std_logic;
  signal branch_flag_is_set_c     : std_logic;
  signal pc_sel_c                 : pc_sel_t;
  signal csr_we_c                 : std_logic;
  signal csr_re_c                 : std_logic;
  signal inst_is_mret_c           : std_logic;
  signal inst_is_ecall_c          : std_logic;
  signal inst_is_ebreak_c         : std_logic;
  signal inst_is_dret_c           : std_logic;
  signal illegal_c                : std_logic;
  signal inst_type_c              : inst_type_t;

begin
  inst_bv    <= to_bitvector(inst_i);
  
  -- Immediate Decoding
  imm_i      <= std_logic_vector(resize(signed(inst_i(31 downto 20)), 32));
  imm_s      <= std_logic_vector(resize(signed(std_logic_vector'(inst_i(31 downto 25) & inst_i(11 downto 7))), 32));
  imm_b      <= std_logic_vector(resize(signed(std_logic_vector'(inst_i(31) & inst_i(7) & inst_i(30 downto 25) & inst_i(11 downto 8) & '0')), 32));
  imm_u      <= inst_i(31 downto 12) & x"000";
  imm_j      <= std_logic_vector(resize(signed(std_logic_vector'(inst_i(31) & inst_i(19 downto 12) & inst_i(20) & inst_i(30 downto 21) & '0')), 32));

  -- Immediate of each format, for the simulation trace (imm_o is selected in
  -- the decode process, by the format of the instruction)
  imm_i_c    <= imm_i;
  imm_s_c    <= imm_s;
  imm_b_c    <= imm_b;
  imm_u_c    <= imm_u;
  imm_j_c    <= imm_j;

  -- Register Addresses
  rd_addr_c  <= rd_addr ;
  rs1_addr_c <= rs1_addr;
  rs2_addr_c <= rs2_addr;

  -- rs1 read : one definition, also used by the FSM (WardRV_decode_pkg)
  rs1_re_c   <= reads_rs1(inst_i, ZICSR);

  -- Illegal instruction : one definition (WardRV_decode_pkg)
  illegal_c  <= is_illegal(inst_i, ZMMUL, M);

  -- Operation of WardRV_fsm_muldiv
  muldiv_op_c <= inst_i(14 downto 12);

  process(all)
  begin
    -- Default assignments
    rd_src_c                 <= RD_SRC_ALU;
    rd_we_c                  <= '0';
    rs2_re_c                 <= '0';
    alu_op_c                 <= ALU_ADD;
    alu_src_a_sel_c          <= ALU_SRC_A_RS1; 
    alu_src_b_sel_c          <= ALU_SRC_B_RS2;
    alu_inv_a_c              <= '0';
    alu_res_we_c             <= '1';
    csr_imm_c                <= '0';
    imm_c                    <= (others => '0');
    mem_req_c                <= '0'; 
    mem_we_c                 <= '0';
    mem_be_c                 <= (others => '0');
    mem_data_unsigned_c      <= '0';
    is_branch_c              <= '0';
    branch_use_flag_equal_c   <= '0';
    branch_use_flag_carry_c  <= '0';
    branch_use_flag_sign_c   <= '0';
    branch_flag_is_set_c     <= '0';
    pc_sel_c                 <= PC_SEL_NEXT;
    inst_type_c              <= I_UNKNOWN;
    csr_we_c                 <= '0';
    csr_re_c                 <= '0';

    inst_is_mret_c           <= '0';
    inst_is_ecall_c          <= '0';
    inst_is_ebreak_c         <= '0';
    inst_is_dret_c           <= '0';
    muldiv_c                 <= '0';
    case opcode is
      when OPC_LUI =>
        rd_we_c         <= '1'; 
        alu_op_c        <= ALU_OR; 
        alu_src_b_sel_c <= ALU_SRC_B_IMM;
        imm_c           <= imm_u;
        inst_type_c     <= I_LUI;
      when OPC_AUIPC =>
        rd_we_c         <= '1';
        alu_src_a_sel_c <= ALU_SRC_A_PC;
        alu_src_b_sel_c <= ALU_SRC_B_IMM;
        imm_c           <= imm_u;
        inst_type_c     <= I_AUIPC;
      when OPC_JAL =>
        rd_we_c         <= '1';
        rd_src_c        <= RD_SRC_PC_PLUS4;
        alu_src_a_sel_c <= ALU_SRC_A_PC;
        alu_src_b_sel_c <= ALU_SRC_B_IMM;
        imm_c           <= imm_j;
        pc_sel_c        <= PC_SEL_JUMP;
        inst_type_c     <= I_JAL;
      when OPC_JALR =>
        rd_we_c         <= '1';
        rd_src_c        <= RD_SRC_PC_PLUS4;
        alu_src_b_sel_c <= ALU_SRC_B_IMM;
        imm_c           <= imm_i;
        pc_sel_c        <= PC_SEL_JUMP;
        inst_type_c     <= I_JALR;
      when OPC_BRANCH =>
        -- S_EXECUTE compares (rs1 - rs2), S_BRANCH computes the target
        -- (pc + imm_b) of a taken branch
        rs2_re_c        <= '1';
        alu_src_a_sel_c <= ALU_SRC_A_RS1;
        alu_src_b_sel_c <= ALU_SRC_B_RS2;
        imm_c           <= imm_b;
        alu_op_c        <= ALU_SUB;
        is_branch_c     <= '1';
        pc_sel_c        <= PC_SEL_BRANCH;
        case funct3 is
          when F3_BEQ =>
            inst_type_c            <= I_BEQ;
            branch_use_flag_equal_c <= '1';
            branch_flag_is_set_c   <= '1';
          when F3_BNE =>
            inst_type_c            <= I_BNE;
            branch_use_flag_equal_c <= '1';
          when F3_BLT =>
            inst_type_c            <= I_BLT;
            branch_use_flag_sign_c <= '1';
            branch_flag_is_set_c   <= '1';
          when F3_BGE =>
            inst_type_c            <= I_BGE;
            branch_use_flag_sign_c <= '1';
          when F3_BLTU=>
            inst_type_c             <= I_BLTU;
            branch_use_flag_carry_c <= '1';
            branch_flag_is_set_c    <= '1';
          when F3_BGEU=>
            inst_type_c             <= I_BGEU;
            branch_use_flag_carry_c <= '1';
          when others => null;
        end case;
      when OPC_LOAD =>
        rd_we_c         <= '1'; 
        rd_src_c        <= RD_SRC_ALU;
        alu_src_b_sel_c <= ALU_SRC_B_IMM;
        imm_c           <= imm_i;
        mem_req_c       <= '1';

        case funct3 is
          when F3_LB =>
            inst_type_c         <= I_LB;
            mem_be_c            <= "0001";
          when F3_LH =>
            inst_type_c         <= I_LH;
            mem_be_c            <= "0011";
          when F3_LW =>
            inst_type_c         <= I_LW;
            mem_be_c            <= "1111";
          when F3_LBU=>
            inst_type_c         <= I_LBU;
            mem_be_c            <= "0001";
            mem_data_unsigned_c <= '1';
          when F3_LHU=>
            inst_type_c         <= I_LHU;
            mem_be_c            <= "0011";
            mem_data_unsigned_c <= '1';
          when others => null;
        end case;
      when OPC_STORE =>
        rs2_re_c        <= '1'; 
        alu_src_b_sel_c <= ALU_SRC_B_IMM;
        imm_c           <= imm_s;
        mem_req_c       <= '1'; 
        mem_we_c        <= '1';
        case funct3 is
          when F3_SB =>
            inst_type_c <= I_SB;
            mem_be_c    <= "0001";
          when F3_SH =>
            inst_type_c <= I_SH;
            mem_be_c    <= "0011";
          when F3_SW =>
            inst_type_c <= I_SW;
            mem_be_c    <= "1111";
          when others => null;
        end case;
      when OPC_OP_IMM =>
        rd_we_c         <= '1'; 
        alu_src_b_sel_c <= ALU_SRC_B_IMM;
        imm_c           <= imm_i;
        case funct3 is
          when F3_ADD  =>
            alu_op_c    <= ALU_ADD;
            inst_type_c <= I_ADDI;
          when F3_SLT  =>
            -- The comparison of a branch (rs1 - rs2 / immediate, flag of BLT) : its
            -- result is written to rd
            alu_op_c    <= ALU_SUB;
            rd_src_c    <= RD_SRC_CMP;
            branch_use_flag_sign_c <= '1';
            branch_flag_is_set_c   <= '1';
            inst_type_c <= I_SLTI;
          when F3_SLTU =>
            alu_op_c    <= ALU_SUB;
            rd_src_c    <= RD_SRC_CMP;
            branch_use_flag_carry_c <= '1';
            branch_flag_is_set_c   <= '1';
            inst_type_c <= I_SLTIU;
          when F3_XOR  =>
            alu_op_c    <= ALU_XOR;
            inst_type_c <= I_XORI;
          when F3_OR   =>
            alu_op_c    <= ALU_OR;
            inst_type_c <= I_ORI;
          when F3_AND  =>
            alu_op_c    <= ALU_AND;
            inst_type_c <= I_ANDI;
          when F3_SLL  =>
            alu_op_c    <= ALU_SLL;
            inst_type_c <= I_SLLI;
          when F3_SRL_SRA => 
            if funct7(5) = '1' then
              alu_op_c    <= ALU_SRA;
              inst_type_c <= I_SRAI;
            else
              alu_op_c    <= ALU_SRL;
              inst_type_c <= I_SRLI;
            end if;
          when others => null;
        end case;
      when OPC_OP =>
        rd_we_c  <= '1';
        rs2_re_c <= '1';
        if funct7 = F7_MULDIV and (M or (ZMMUL and funct3(2) = '0')) then
          -- Multiplication / division : WardRV_fsm_muldiv in S_EXECUTE,
          -- rd <= alu_res_r
          muldiv_c <= '1';
          case funct3 is
            when F3_MUL    => inst_type_c <= I_MUL;
            when F3_MULH   => inst_type_c <= I_MULH;
            when F3_MULHSU => inst_type_c <= I_MULHSU;
            when F3_MULHU  => inst_type_c <= I_MULHU;
            when F3_DIV    => inst_type_c <= I_DIV;
            when F3_DIVU   => inst_type_c <= I_DIVU;
            when F3_REM    => inst_type_c <= I_REM;
            when others    => inst_type_c <= I_REMU;
          end case;
        else
          case funct3 is
            when F3_ADD => 
              if funct7(5) = '1' then
                alu_op_c    <= ALU_SUB;
                inst_type_c <= I_SUB;
              else
                alu_op_c    <= ALU_ADD;
                inst_type_c <= I_ADD;
              end if;
            when F3_SLL =>
              alu_op_c    <= ALU_SLL;
              inst_type_c <= I_SLL;
            when F3_SLT =>
              alu_op_c    <= ALU_SUB;
              rd_src_c    <= RD_SRC_CMP;
              branch_use_flag_sign_c <= '1';
              branch_flag_is_set_c   <= '1';
              inst_type_c <= I_SLT;
            when F3_SLTU=>
              alu_op_c    <= ALU_SUB;
              rd_src_c    <= RD_SRC_CMP;
              branch_use_flag_carry_c <= '1';
              branch_flag_is_set_c   <= '1';
              inst_type_c <= I_SLTU;
            when F3_XOR =>
              alu_op_c    <= ALU_XOR;
              inst_type_c <= I_XOR;
            when F3_SRL_SRA => 
              if funct7(5) = '1' then
                alu_op_c    <= ALU_SRA;
                inst_type_c <= I_SRA;
              else
                alu_op_c    <= ALU_SRL;
                inst_type_c <= I_SRL;
              end if;
            when F3_OR  =>
              alu_op_c    <= ALU_OR;
              inst_type_c <= I_OR;
            when F3_AND =>
              alu_op_c    <= ALU_AND;
              inst_type_c <= I_AND;
            when others => null;
          end case;
        end if;
      when OPC_SYSTEM =>
        -- Without Zicsr : no CSR, no trap. The CSR instructions, MRET and
        -- ECALL are NOPs (EBREAK and DRET only matter with the debug unit,
        -- which needs Zicsr)
        if not ZICSR and not (funct3 = F3_PRIV and inst_bv(31 downto 20) /= F12_MRET)
        then
          inst_type_c <= I_UNKNOWN;
        else
          -- A CSR instruction keeps bits 31..12 of the instruction (the U
          -- format) in the immediate register : the address of the CSR
          -- (31..20) and zimm (19..15), no register of their own
          imm_c <= imm_u;
          case funct3 is
            when F3_PRIV =>
              case inst_bv(31 downto 20) is
                when F12_MRET =>

                  -- Target : x0 (rs1 = 0) + mepc in alu_res_r, as a jump
                  csr_re_c        <= '1';
                  imm_c           <= CSR_MEPC & x"00000";  -- Address of the CSR read
                  alu_src_b_sel_c <= ALU_SRC_B_CSR;
                  pc_sel_c        <= PC_SEL_JUMP;
                  inst_is_mret_c  <= '1';

                  inst_type_c <= I_MRET;
                when F12_ECALL =>
                  -- Environment call exception (S_EXECUTE -> S_TRAP)
                  if ZICSR then
                    inst_is_ecall_c <= '1';
                  end if;
                  inst_type_c      <= I_ECALL;
                when F12_EBREAK =>
                  inst_is_ebreak_c <= '1';
                  inst_type_c      <= I_EBREAK;
                when F12_DRET =>
                  inst_is_dret_c   <= '1';
                  inst_type_c      <= I_DRET;
                when others =>
                  inst_type_c <= I_UNKNOWN;
              end case;
            when F3_CSRRW =>
              rd_we_c         <= '1';
              rd_src_c        <= RD_SRC_CSR;
              alu_res_we_c    <= '0';  -- The new value is rs1, already in alu_res_r
              csr_we_c        <= '1';
              csr_re_c        <= '0' when rd_addr = "00000" else '1';
              inst_type_c     <= I_CSRRW;

            when F3_CSRRS =>
              rd_we_c         <= '1';
              rd_src_c        <= RD_SRC_CSR;
              alu_src_a_sel_c <= ALU_SRC_A_RS1;
              alu_src_b_sel_c <= ALU_SRC_B_CSR;
              alu_op_c        <= ALU_OR;
              csr_we_c        <= '0' when rs1_addr = "00000" else '1';
              csr_re_c        <= '1';
              inst_type_c     <= I_CSRRS;

            when F3_CSRRC =>
              rd_we_c         <= '1';
              rd_src_c        <= RD_SRC_CSR;
              alu_src_a_sel_c <= ALU_SRC_A_RS1;
              alu_src_b_sel_c <= ALU_SRC_B_CSR;
              alu_op_c        <= ALU_AND; -- csr and not src_a : source A inverted
              alu_inv_a_c     <= '1';
              csr_we_c        <= '0' when rs1_addr = "00000" else '1';
              csr_re_c        <= '1';
              inst_type_c     <= I_CSRRC;

            when F3_CSRRWI =>
              rd_we_c         <= '1';
              rd_src_c        <= RD_SRC_CSR;
              csr_imm_c       <= '1';
              alu_res_we_c    <= '0';  -- The new value is zimm, already in alu_res_r
              csr_we_c        <= '1';
              csr_re_c        <= '0' when rd_addr = "00000" else '1';
              inst_type_c     <= I_CSRRWI;

            when F3_CSRRSI =>
              rd_we_c         <= '1';
              rd_src_c        <= RD_SRC_CSR;
              csr_imm_c       <= '1';
              alu_src_b_sel_c <= ALU_SRC_B_CSR;
              alu_op_c        <= ALU_OR;
              csr_we_c        <= '0' when rs1_addr = "00000" else '1';
              csr_re_c        <= '1';
              inst_type_c     <= I_CSRRSI;

            when F3_CSRRCI =>
              rd_we_c         <= '1';
              rd_src_c        <= RD_SRC_CSR;
              csr_imm_c       <= '1';
              alu_src_b_sel_c <= ALU_SRC_B_CSR;
              alu_op_c        <= ALU_AND; -- csr and not src_a : source A inverted
              alu_inv_a_c     <= '1';
              csr_we_c        <= '0' when rs1_addr = "00000" else '1';
              csr_re_c        <= '1';
              inst_type_c     <= I_CSRRCI;

            when others => null;
          end case;
        end if;
      when others =>
        inst_type_c <= I_UNKNOWN;
    end case;

    -- rd_we must be 0 if rd_addr is x0
    if unsigned(inst_i(11 downto 7)) = 0 then
      rd_we_c <= '0';
    end if;
  end process;

  -- Registered outputs : loaded when the instruction arrives (load_i, the
  -- last cycle of S_FETCH_DECODE), held until the next one. The decoding is
  -- done in S_FETCH_DECODE, beside the read of the register file : the ALU of
  -- S_EXECUTE starts from registers (operands, operation, immediate).
  csr_access_in_o <= csr_re_c or csr_we_c;

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      imm_i_o                  <= (others => '0');
      imm_s_o                  <= (others => '0');
      imm_b_o                  <= (others => '0');
      imm_u_o                  <= (others => '0');
      imm_j_o                  <= (others => '0');
      imm_o                    <= (others => '0');
      rd_addr_o                <= (others => '0');
      rs1_addr_o               <= (others => '0');
      rs2_addr_o               <= (others => '0');
      rd_src_o                 <= (others => '0');
      rd_we_o                  <= '0';
      rs1_re_o                 <= '0';
      rs2_re_o                 <= '0';
      alu_op_o                 <= ALU_ADD;
      alu_src_a_sel_o          <= (others => '0');
      alu_src_b_sel_o          <= (others => '0');
      alu_inv_a_o              <= '0';
      alu_inv_b_o              <= '0';
      alu_res_we_o             <= '1';
      csr_imm_o                <= '0';
      muldiv_o                 <= '0';
      muldiv_op_o              <= (others => '0');
      mem_req_o                <= '0';
      mem_we_o                 <= '0';
      mem_be_o                 <= (others => '0');
      mem_data_unsigned_o      <= '0';
      is_branch_o              <= '0';
      branch_use_flag_equal_o   <= '0';
      branch_use_flag_carry_o  <= '0';
      branch_use_flag_sign_o   <= '0';
      branch_flag_is_set_o     <= '0';
      pc_sel_o                 <= (others => '0');
      csr_we_o                 <= '0';
      csr_re_o                 <= '0';
      inst_is_mret_o           <= '0';
      inst_is_ecall_o          <= '0';
      inst_is_ebreak_o         <= '0';
      inst_is_dret_o           <= '0';
      illegal_o                <= '0';
      inst_type_o              <= I_UNKNOWN;
    elsif rising_edge(clk_i) then
      if load_i = '1' then
        imm_i_o                  <= imm_i_c;
        imm_s_o                  <= imm_s_c;
        imm_b_o                  <= imm_b_c;
        imm_u_o                  <= imm_u_c;
        imm_j_o                  <= imm_j_c;
        imm_o                    <= imm_c;
        rd_addr_o                <= rd_addr_c;
        rs1_addr_o               <= rs1_addr_c;
        rs2_addr_o               <= rs2_addr_c;
        rd_src_o                 <= rd_src_c;
        rd_we_o                  <= rd_we_c;
        rs1_re_o                 <= rs1_re_c;
        rs2_re_o                 <= rs2_re_c;
        muldiv_o                 <= muldiv_c;
        muldiv_op_o              <= muldiv_op_c;
        mem_req_o                <= mem_req_c;
        mem_we_o                 <= mem_we_c;
        mem_be_o                 <= mem_be_c;
        mem_data_unsigned_o      <= mem_data_unsigned_c;
        is_branch_o              <= is_branch_c;
        branch_use_flag_equal_o   <= branch_use_flag_equal_c;
        branch_use_flag_carry_o  <= branch_use_flag_carry_c;
        branch_use_flag_sign_o   <= branch_use_flag_sign_c;
        branch_flag_is_set_o     <= branch_flag_is_set_c;
        pc_sel_o                 <= pc_sel_c;
        csr_we_o                 <= csr_we_c;
        csr_re_o                 <= csr_re_c;
        csr_imm_o                <= csr_imm_c;
        alu_res_we_o             <= alu_res_we_c;
        inst_is_mret_o           <= inst_is_mret_c;
        inst_is_ecall_o          <= inst_is_ecall_c;
        inst_is_ebreak_o         <= inst_is_ebreak_c;
        inst_is_dret_o           <= inst_is_dret_c;
        illegal_o                <= illegal_c;
        inst_type_o              <= inst_type_c;
      end if;

      -- ALU controls : the ones of the cycle, straight from these registers
      -- to the ALU (no multiplexer by the state in front of the adder).
      -- pc + 4 in S_FETCH_DECODE (loaded the cycle before), then the
      -- operation of the instruction (S_EXECUTE), then the target of a
      -- branch, pc + immediate (S_BRANCH : loaded at the end of S_EXECUTE of
      -- every branch, taken or not : it does not wait for the comparison).
      -- A multiplication / division : the operations of WardRV_fsm_muldiv,
      -- each loaded at the end of the previous one.
      if load_i = '1' then
        alu_op_o                 <= alu_op_c;
        alu_src_a_sel_o          <= alu_src_a_sel_c;
        alu_src_b_sel_o          <= alu_src_b_sel_c;
        alu_inv_a_o              <= alu_inv_a_c;
      elsif alu_muldiv_i = '1' then
        alu_op_o                 <= ALU_ADD;
        if alu_muldiv_a_lo_i = '1' then
          alu_src_a_sel_o        <= ALU_SRC_A_RS1;
        else
          alu_src_a_sel_o        <= ALU_SRC_A_MULDIV;
        end if;
        if alu_muldiv_b_rs2_i = '1' then
          alu_src_b_sel_o        <= ALU_SRC_B_RS2;
        else
          alu_src_b_sel_o        <= ALU_SRC_B_IMM;
        end if;
        alu_inv_a_o              <= alu_muldiv_inv_a_i;
      elsif alu_branch_i = '1' then
        alu_op_o                 <= ALU_ADD;
        alu_src_a_sel_o          <= ALU_SRC_A_PC;
        alu_src_b_sel_o          <= ALU_SRC_B_IMM;
        alu_inv_a_o              <= '0';
      elsif alu_pc_seq_i = '1' then
        alu_op_o                 <= ALU_ADD;
        alu_src_a_sel_o          <= ALU_SRC_A_PC;
        alu_src_b_sel_o          <= ALU_SRC_B_IMM_4;
        alu_inv_a_o              <= '0';
      end if;

      -- Inversion of source B (a subtraction) : the same loads. The one of a
      -- multiplication / division is tested first : after a step of a
      -- division its value comes from the end of the adder (the sign of the
      -- remainder), it crosses one multiplexer.
      if alu_muldiv_i = '1' then
        alu_inv_b_o              <= alu_muldiv_inv_b_i;
      elsif load_i = '1' then
        if alu_op_c = ALU_SUB then
          alu_inv_b_o            <= '1';
        else
          alu_inv_b_o            <= '0';
        end if;
      elsif alu_branch_i = '1' or alu_pc_seq_i = '1' then
        alu_inv_b_o              <= '0';
      end if;
    end if;
  end process;
end architecture behavioural;