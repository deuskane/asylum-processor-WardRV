-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : WardRV_decode_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: 
-- This package defines the types and constants used for instruction decoding 
-- and FSM control signals throughout the processor.
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-02-01  1.0      mrosiere Created
-- 2026-11-20  1.1      mrosiere ALU source B : 2 bits (RS2, IMM, IMM_4, CSR)
-- 2026-12-19  1.2      mrosiere Function reads_rs1 (decoder, and the FSM reads
--                               rs1 when the instruction arrives)
-- 2026-12-19  1.3      mrosiere reads_rs1 also used by WardRV_fsm_fetch (rs1 of
--                               the instruction that arrives)
-- 2026-12-19  1.4      mrosiere Function is_illegal : the encodings of RV32I,
--                               Zicsr and the privileged instructions
-- 2026-12-20  1.5      mrosiere is_illegal : the multiplications with Zmmul
-- 2026-12-20  1.6      mrosiere is_illegal : the divisions with M
-- 2026-12-20  1.7      mrosiere ALU_SRC_A_MULDIV : source A from WardRV_fsm_muldiv
-- 2026-12-20  1.8      mrosiere PC_SEL_XEPC removed (MRET : PC_SEL_JUMP, mepc
--                               through the ALU)
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;

library asylum;
use     asylum.RV_pkg.all;

package WardRV_decode_pkg is

  -- ALU Source A Selection
  --type alu_src_a_sel_t is (ALU_SRC_A_RS1, ALU_SRC_A_PC);
  subtype alu_src_a_sel_t is std_logic_vector(1 downto 0);
  constant ALU_SRC_A_RS1     : std_logic_vector(1 downto 0):= "00";
  constant ALU_SRC_A_PC      : std_logic_vector(1 downto 0):= "01";
  constant ALU_SRC_A_IMM_CSR : std_logic_vector(1 downto 0):= "10";
  constant ALU_SRC_A_MULDIV  : std_logic_vector(1 downto 0):= "11"; -- acc of WardRV_fsm_muldiv (selected by the FSM, not by the decoder)

  -- ALU Source B Selection
  subtype alu_src_b_sel_t is std_logic_vector(1 downto 0);
  constant ALU_SRC_B_RS2     : std_logic_vector(1 downto 0) := "00";
  constant ALU_SRC_B_IMM     : std_logic_vector(1 downto 0) := "01"; -- Immediate of the instruction
  constant ALU_SRC_B_IMM_4   : std_logic_vector(1 downto 0) := "10";
  constant ALU_SRC_B_CSR     : std_logic_vector(1 downto 0) := "11";


  -- PC Source Selection
  --type pc_sel_t is (PC_SEL_NEXT, PC_SEL_BRANCH, PC_SEL_JUMP);
  subtype  pc_sel_t is std_logic_vector(1 downto 0);
  constant PC_SEL_NEXT     : std_logic_vector(1 downto 0) := "00"; -- PC + 4
  constant PC_SEL_BRANCH   : std_logic_vector(1 downto 0) := "10"; -- Branchements
  constant PC_SEL_JUMP     : std_logic_vector(1 downto 0) := "11"; -- JAL, JALR, MRET (target in alu_res_r)
  
  -- RD Source Selection (for writeback)
  --type rd_src_t is (RD_SRC_ALU, RD_SRC_MEM, RD_SRC_PC_PLUS4);
  subtype  rd_src_t is std_logic_vector(1 downto 0);
  constant RD_SRC_ALU      : std_logic_vector(1 downto 0) := "00"; -- ALU result
  constant RD_SRC_MEM      : std_logic_vector(1 downto 0) := "01"; -- Load instructions
  constant RD_SRC_PC_PLUS4 : std_logic_vector(1 downto 0) := "10"; -- JAL, JALR
  constant RD_SRC_CSR      : std_logic_vector(1 downto 0) := "11"; -- CSR instructions

  -- '1' when the instruction reads rs1 : JALR, branches, loads, stores, the
  -- arithmetic and logic instructions, CSRRW / CSRRS / CSRRC (with Zicsr). In
  -- the others (LUI, AUIPC, JAL, CSR immediate forms ...) the bits 19..15 are
  -- not a register.
  function reads_rs1(inst : std_logic_vector(31 downto 0); zicsr : boolean) return std_logic;

  -- '1' when the instruction is not an encoding of RV32I, Zicsr, of the
  -- privileged instructions of WardRV (ECALL, EBREAK, MRET, WFI, DRET), with
  -- zmmul or m of the multiplications (MUL, MULH, MULHSU, MULHU), with m of
  -- the divisions (DIV, DIVU, REM, REMU) : an other opcode (A, F, a
  -- compressed instruction : bits 1..0 /= 11, the word 0), a reserved funct3
  -- / funct7, FENCE.I (Zifencei). The address of a CSR is checked by the CSR
  -- units, DRET outside the debug mode by the FSM.
  function is_illegal(inst : std_logic_vector(31 downto 0); zmmul : boolean; m : boolean) return std_logic;

end package;

package body WardRV_decode_pkg is

  function reads_rs1(inst : std_logic_vector(31 downto 0); zicsr : boolean) return std_logic is
    constant opcode : bit_vector(6 downto 0) := to_bitvector(inst( 6 downto  0));
    constant funct3 : bit_vector(2 downto 0) := to_bitvector(inst(14 downto 12));
  begin
    case opcode is
      when OPC_JALR | OPC_BRANCH | OPC_LOAD | OPC_STORE | OPC_OP_IMM | OPC_OP =>
        return '1';
      when OPC_SYSTEM =>
        if zicsr and (funct3 = F3_CSRRW or funct3 = F3_CSRRS or funct3 = F3_CSRRC)
        then
          return '1';
        end if;
        return '0';
      when others =>
        return '0';
    end case;
  end function;

  function is_illegal(inst : std_logic_vector(31 downto 0); zmmul : boolean; m : boolean) return std_logic is
    constant opcode : bit_vector( 6 downto 0) := to_bitvector(inst( 6 downto  0));
    constant funct3 : bit_vector( 2 downto 0) := to_bitvector(inst(14 downto 12));
    constant funct7 : bit_vector( 6 downto 0) := to_bitvector(inst(31 downto 25));
    constant funct12: bit_vector(11 downto 0) := to_bitvector(inst(31 downto 20));
    constant rs1_rd : bit_vector( 9 downto 0) := to_bitvector(inst(19 downto 15) & inst(11 downto 7));
    variable legal  : boolean;
  begin
    case opcode is
      when OPC_LUI | OPC_AUIPC | OPC_JAL =>
        legal := true;
      when OPC_JALR =>
        legal := funct3 = "000";
      when OPC_BRANCH =>
        legal := funct3 /= "010" and funct3 /= "011";
      when OPC_LOAD =>
        legal := funct3 = F3_LB or funct3 = F3_LH or funct3 = F3_LW or funct3 = F3_LBU or funct3 = F3_LHU;
      when OPC_STORE =>
        legal := funct3 = F3_SB or funct3 = F3_SH or funct3 = F3_SW;
      when OPC_OP_IMM =>
        -- Shifts : shamt of 5 bits (bit 25 = 0), SRAI with funct7 = 0100000
        legal := (funct3 /= F3_SLL     or funct7 = F7_DEFAULT) and
                 (funct3 /= F3_SRL_SRA or funct7 = F7_DEFAULT or funct7 = F7_ALT);
      when OPC_OP =>
        -- funct7 = 0100000 : SUB and SRA only ; 0000001 : the multiplications
        -- (funct3 = 0xx) with Zmmul or M, the divisions (1xx) with M
        legal := funct7 = F7_DEFAULT or
                 (funct7 = F7_ALT and (funct3 = F3_ADD_SUB or funct3 = F3_SRL_SRA)) or
                 (funct7 = F7_MULDIV and (m or (zmmul and funct3(2) = '0')));
      when OPC_MISC_MEM =>
        legal := funct3 = "000";                   -- FENCE (FENCE.I : Zifencei)
      when OPC_SYSTEM =>
        if funct3 = F3_PRIV then
          legal := rs1_rd = "0000000000" and
                   (funct12 = F12_ECALL or funct12 = F12_EBREAK or funct12 = F12_MRET or
                    funct12 = F12_WFI   or funct12 = F12_DRET);
        else
          legal := funct3 /= "100";                -- CSR instructions
        end if;
      when others =>
        legal := false;
    end case;
    if legal then
      return '0';
    end if;
    return '1';
  end function;

end package body;