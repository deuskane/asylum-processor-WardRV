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
    inst_i                   : in  std_logic_vector(31 downto 0);
    -- Immediates       
    imm_i_o                  : out std_logic_vector(31 downto 0);
    imm_s_o                  : out std_logic_vector(31 downto 0);
    imm_b_o                  : out std_logic_vector(31 downto 0);
    imm_u_o                  : out std_logic_vector(31 downto 0);
    imm_j_o                  : out std_logic_vector(31 downto 0);
    imm_csr_o                : out std_logic_vector(31 downto 0);
    imm_o                    : out std_logic_vector(31 downto 0); -- Immediate of the instruction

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
    alu_src_a_sel_o          : out alu_src_a_sel_t; -- 0: RS1, 1: PC
    alu_src_b_sel_o          : out alu_src_b_sel_t; -- ALU_SRC_B_* : RS2, IMM (imm_o), IMM_4, CSR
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
    branch_use_flag_zero_o   : out std_logic;
    branch_use_flag_carry_o  : out std_logic;
    branch_use_flag_sign_o   : out std_logic;
    branch_flag_is_set_o     : out std_logic;
    pc_sel_o                 : out pc_sel_t;

    -- CSR Control
    csr_we_o                 : out std_logic;
    csr_re_o                 : out std_logic;
    csr_addr_o               : out std_logic_vector(11 downto 0);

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
  imm_i_o    <= imm_i;
  imm_s_o    <= imm_s;
  imm_b_o    <= imm_b;
  imm_u_o    <= imm_u;
  imm_j_o    <= imm_j;
  imm_csr_o  <= std_logic_vector(resize(unsigned(inst_i(19 downto 15)), 32));

  -- Register Addresses
  rd_addr_o  <= rd_addr ;
  rs1_addr_o <= rs1_addr;
  rs2_addr_o <= rs2_addr;

  -- rs1 read : one definition, also used by the FSM (WardRV_decode_pkg)
  rs1_re_o   <= reads_rs1(inst_i, ZICSR);

  -- Illegal instruction : one definition (WardRV_decode_pkg)
  illegal_o  <= is_illegal(inst_i, ZMMUL, M);

  -- Operation of WardRV_fsm_muldiv
  muldiv_op_o <= inst_i(14 downto 12);

  process(all)
  begin
    -- Default assignments
    rd_src_o                 <= RD_SRC_ALU;
    rd_we_o                  <= '0';
    rs2_re_o                 <= '0';
    alu_op_o                 <= ALU_ADD;
    alu_src_a_sel_o          <= ALU_SRC_A_RS1; 
    alu_src_b_sel_o          <= ALU_SRC_B_RS2;
    imm_o                    <= (others => '0');
    mem_req_o                <= '0'; 
    mem_we_o                 <= '0';
    mem_be_o                 <= (others => '0');
    mem_data_unsigned_o      <= '0';
    is_branch_o              <= '0';
    branch_use_flag_zero_o   <= '0';
    branch_use_flag_carry_o  <= '0';
    branch_use_flag_sign_o   <= '0';
    branch_flag_is_set_o     <= '0';
    pc_sel_o                 <= PC_SEL_NEXT;
    inst_type_o              <= I_UNKNOWN;
    csr_we_o                 <= '0';
    csr_re_o                 <= '0';
    csr_addr_o               <= inst_i(31 downto 20); -- Adresse CSR par défaut

    inst_is_mret_o           <= '0';
    inst_is_ecall_o          <= '0';
    inst_is_ebreak_o         <= '0';
    inst_is_dret_o           <= '0';
    muldiv_o                 <= '0';
    case opcode is
      when OPC_LUI =>
        rd_we_o         <= '1'; 
        alu_op_o        <= ALU_OR; 
        alu_src_b_sel_o <= ALU_SRC_B_IMM;
        imm_o           <= imm_u;
        inst_type_o     <= I_LUI;
      when OPC_AUIPC =>
        rd_we_o         <= '1';
        alu_src_a_sel_o <= ALU_SRC_A_PC;
        alu_src_b_sel_o <= ALU_SRC_B_IMM;
        imm_o           <= imm_u;
        inst_type_o     <= I_AUIPC;
      when OPC_JAL =>
        rd_we_o         <= '1';
        rd_src_o        <= RD_SRC_PC_PLUS4;
        alu_src_a_sel_o <= ALU_SRC_A_PC;
        alu_src_b_sel_o <= ALU_SRC_B_IMM;
        imm_o           <= imm_j;
        pc_sel_o        <= PC_SEL_JUMP;
        inst_type_o     <= I_JAL;
      when OPC_JALR =>
        rd_we_o         <= '1';
        rd_src_o        <= RD_SRC_PC_PLUS4;
        alu_src_b_sel_o <= ALU_SRC_B_IMM;
        imm_o           <= imm_i;
        pc_sel_o        <= PC_SEL_JUMP;
        inst_type_o     <= I_JALR;
      when OPC_BRANCH =>
        rs2_re_o        <= '1';
        alu_src_a_sel_o <= ALU_SRC_A_PC;
        alu_src_b_sel_o <= ALU_SRC_B_IMM;
        imm_o           <= imm_b;
        alu_op_o        <= ALU_ADD;
        is_branch_o     <= '1';
        pc_sel_o        <= PC_SEL_BRANCH;
        case funct3 is
          when F3_BEQ =>
            inst_type_o            <= I_BEQ;
            branch_use_flag_zero_o <= '1';
            branch_flag_is_set_o   <= '1';
          when F3_BNE =>
            inst_type_o            <= I_BNE;
            branch_use_flag_zero_o <= '1';
          when F3_BLT =>
            inst_type_o            <= I_BLT;
            branch_use_flag_sign_o <= '1';
            branch_flag_is_set_o   <= '1';
          when F3_BGE =>
            inst_type_o            <= I_BGE;
            branch_use_flag_sign_o <= '1';
          when F3_BLTU=>
            inst_type_o             <= I_BLTU;
            branch_use_flag_carry_o <= '1';
            branch_flag_is_set_o    <= '1';
          when F3_BGEU=>
            inst_type_o             <= I_BGEU;
            branch_use_flag_carry_o <= '1';
          when others => null;
        end case;
      when OPC_LOAD =>
        rd_we_o         <= '1'; 
        rd_src_o        <= RD_SRC_MEM;
        alu_src_b_sel_o <= ALU_SRC_B_IMM;
        imm_o           <= imm_i;
        mem_req_o       <= '1';

        case funct3 is
          when F3_LB =>
            inst_type_o         <= I_LB;
            mem_be_o            <= "0001";
          when F3_LH =>
            inst_type_o         <= I_LH;
            mem_be_o            <= "0011";
          when F3_LW =>
            inst_type_o         <= I_LW;
            mem_be_o            <= "1111";
          when F3_LBU=>
            inst_type_o         <= I_LBU;
            mem_be_o            <= "0001";
            mem_data_unsigned_o <= '1';
          when F3_LHU=>
            inst_type_o         <= I_LHU;
            mem_be_o            <= "0011";
            mem_data_unsigned_o <= '1';
          when others => null;
        end case;
      when OPC_STORE =>
        rs2_re_o        <= '1'; 
        alu_src_b_sel_o <= ALU_SRC_B_IMM;
        imm_o           <= imm_s;
        mem_req_o       <= '1'; 
        mem_we_o        <= '1';
        case funct3 is
          when F3_SB =>
            inst_type_o <= I_SB;
            mem_be_o    <= "0001";
          when F3_SH =>
            inst_type_o <= I_SH;
            mem_be_o    <= "0011";
          when F3_SW =>
            inst_type_o <= I_SW;
            mem_be_o    <= "1111";
          when others => null;
        end case;
      when OPC_OP_IMM =>
        rd_we_o         <= '1'; 
        alu_src_b_sel_o <= ALU_SRC_B_IMM;
        imm_o           <= imm_i;
        case funct3 is
          when F3_ADD  =>
            alu_op_o    <= ALU_ADD;
            inst_type_o <= I_ADDI;
          when F3_SLT  =>
            alu_op_o    <= ALU_SLT;
            inst_type_o <= I_SLTI;
          when F3_SLTU =>
            alu_op_o    <= ALU_SLTU;
            inst_type_o <= I_SLTIU;
          when F3_XOR  =>
            alu_op_o    <= ALU_XOR;
            inst_type_o <= I_XORI;
          when F3_OR   =>
            alu_op_o    <= ALU_OR;
            inst_type_o <= I_ORI;
          when F3_AND  =>
            alu_op_o    <= ALU_AND;
            inst_type_o <= I_ANDI;
          when F3_SLL  =>
            alu_op_o    <= ALU_SLL;
            inst_type_o <= I_SLLI;
          when F3_SRL_SRA => 
            if funct7(5) = '1' then
              alu_op_o    <= ALU_SRA;
              inst_type_o <= I_SRAI;
            else
              alu_op_o    <= ALU_SRL;
              inst_type_o <= I_SRLI;
            end if;
          when others => null;
        end case;
      when OPC_OP =>
        rd_we_o  <= '1';
        rs2_re_o <= '1';
        if funct7 = F7_MULDIV and (M or (ZMMUL and funct3(2) = '0')) then
          -- Multiplication / division : WardRV_fsm_muldiv in S_EXECUTE,
          -- rd <= alu_res_r
          muldiv_o <= '1';
          case funct3 is
            when F3_MUL    => inst_type_o <= I_MUL;
            when F3_MULH   => inst_type_o <= I_MULH;
            when F3_MULHSU => inst_type_o <= I_MULHSU;
            when F3_MULHU  => inst_type_o <= I_MULHU;
            when F3_DIV    => inst_type_o <= I_DIV;
            when F3_DIVU   => inst_type_o <= I_DIVU;
            when F3_REM    => inst_type_o <= I_REM;
            when others    => inst_type_o <= I_REMU;
          end case;
        else
          case funct3 is
            when F3_ADD => 
              if funct7(5) = '1' then
                alu_op_o    <= ALU_SUB;
                inst_type_o <= I_SUB;
              else
                alu_op_o    <= ALU_ADD;
                inst_type_o <= I_ADD;
              end if;
            when F3_SLL =>
              alu_op_o    <= ALU_SLL;
              inst_type_o <= I_SLL;
            when F3_SLT =>
              alu_op_o    <= ALU_SLT;
              inst_type_o <= I_SLT;
            when F3_SLTU=>
              alu_op_o    <= ALU_SLTU;
              inst_type_o <= I_SLTU;
            when F3_XOR =>
              alu_op_o    <= ALU_XOR;
              inst_type_o <= I_XOR;
            when F3_SRL_SRA => 
              if funct7(5) = '1' then
                alu_op_o    <= ALU_SRA;
                inst_type_o <= I_SRA;
              else
                alu_op_o    <= ALU_SRL;
                inst_type_o <= I_SRL;
              end if;
            when F3_OR  =>
              alu_op_o    <= ALU_OR;
              inst_type_o <= I_OR;
            when F3_AND =>
              alu_op_o    <= ALU_AND;
              inst_type_o <= I_AND;
            when others => null;
          end case;
        end if;
      when OPC_SYSTEM =>
        -- Without Zicsr : no CSR, no trap. The CSR instructions, MRET and
        -- ECALL are NOPs (EBREAK and DRET only matter with the debug unit,
        -- which needs Zicsr)
        if not ZICSR and not (funct3 = F3_PRIV and inst_bv(31 downto 20) /= F12_MRET)
        then
          inst_type_o <= I_UNKNOWN;
        else
          case funct3 is
            when F3_PRIV =>
              case inst_bv(31 downto 20) is
                when F12_MRET =>

                  -- Target : x0 (rs1 = 0) + mepc in alu_res_r, as a jump
                  csr_re_o        <= '1';
                  csr_addr_o      <= CSR_MEPC;
                  alu_src_b_sel_o <= ALU_SRC_B_CSR;
                  pc_sel_o        <= PC_SEL_JUMP;
                  inst_is_mret_o  <= '1';

                  inst_type_o <= I_MRET;
                when F12_ECALL =>
                  -- Environment call exception (S_EXECUTE -> S_TRAP)
                  if ZICSR then
                    inst_is_ecall_o <= '1';
                  end if;
                  inst_type_o      <= I_ECALL;
                when F12_EBREAK =>
                  inst_is_ebreak_o <= '1';
                  inst_type_o      <= I_EBREAK;
                when F12_DRET =>
                  inst_is_dret_o   <= '1';
                  inst_type_o      <= I_DRET;
                when others =>
                  inst_type_o <= I_UNKNOWN;
              end case;
            when F3_CSRRW =>
              rd_we_o         <= '1';
              rd_src_o        <= RD_SRC_CSR;
              alu_src_a_sel_o <= ALU_SRC_A_RS1;
              alu_src_b_sel_o <= ALU_SRC_B_RS2; -- will be 0
              alu_op_o        <= ALU_OR;
              csr_we_o        <= '1';
              csr_re_o        <= '0' when rd_addr = "00000" else '1';
              inst_type_o     <= I_CSRRW;

            when F3_CSRRS =>
              rd_we_o         <= '1';
              rd_src_o        <= RD_SRC_CSR;
              alu_src_a_sel_o <= ALU_SRC_A_RS1;
              alu_src_b_sel_o <= ALU_SRC_B_CSR;
              alu_op_o        <= ALU_OR;
              csr_we_o        <= '0' when rs1_addr = "00000" else '1';
              csr_re_o        <= '1';
              inst_type_o     <= I_CSRRS;

            when F3_CSRRC =>
              rd_we_o         <= '1';
              rd_src_o        <= RD_SRC_CSR;
              alu_src_a_sel_o <= ALU_SRC_A_RS1;
              alu_src_b_sel_o <= ALU_SRC_B_CSR;
              alu_op_o        <= ALU_CLR; -- csr and not src_a
              csr_we_o        <= '0' when rs1_addr = "00000" else '1';
              csr_re_o        <= '1';
              inst_type_o     <= I_CSRRC;

            when F3_CSRRWI =>
              rd_we_o         <= '1';
              rd_src_o        <= RD_SRC_CSR;
              alu_src_a_sel_o <= ALU_SRC_A_IMM_CSR;
              alu_src_b_sel_o <= ALU_SRC_B_RS2; -- will be 0
              alu_op_o        <= ALU_OR;
              csr_we_o        <= '1';
              csr_re_o        <= '0' when rd_addr = "00000" else '1';
              inst_type_o     <= I_CSRRWI;

            when F3_CSRRSI =>
              rd_we_o         <= '1';
              rd_src_o        <= RD_SRC_CSR;
              alu_src_a_sel_o <= ALU_SRC_A_IMM_CSR;
              alu_src_b_sel_o <= ALU_SRC_B_CSR;
              alu_op_o        <= ALU_OR;
              csr_we_o        <= '0' when rs1_addr = "00000" else '1';
              csr_re_o        <= '1';
              inst_type_o     <= I_CSRRSI;

            when F3_CSRRCI =>
              rd_we_o         <= '1';
              rd_src_o        <= RD_SRC_CSR;
              alu_src_a_sel_o <= ALU_SRC_A_IMM_CSR;
              alu_src_b_sel_o <= ALU_SRC_B_CSR;
              alu_op_o        <= ALU_CLR; -- csr and not src_a
              csr_we_o        <= '0' when rs1_addr = "00000" else '1';
              csr_re_o        <= '1';
              inst_type_o     <= I_CSRRCI;

            when others => null;
          end case;
        end if;
      when others =>
        inst_type_o <= I_UNKNOWN;
    end case;

    -- rd_we must be 0 if rd_addr is x0
    if unsigned(inst_i(11 downto 7)) = 0 then
      rd_we_o <= '0';
    end if;
  end process;
end architecture behavioural;