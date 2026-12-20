-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : RV_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: 
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-02-01  1.0      mrosiere Created
-- 2026-03-21  1.1      mrosiere Updated with new instruction types and names
-- 2026-11-17  1.2      mrosiere Add DRET, trigger and debug CSR addresses,
--                               I-type / S-type instruction encoders
-- 2026-12-19  1.3      mrosiere mcause values of the breakpoint exception and
--                               of the machine external interrupt
-- 2026-12-19  1.4      mrosiere mcause values of the environment call (ECALL)
--                               and of the machine timer interrupt
-- 2026-12-19  1.5      mrosiere mcause values of the illegal instruction and
--                               of the misaligned addresses
-- 2026-12-20  1.6      mrosiere Funct7 and funct3 of the multiplications
--                               (Zmmul) and of the divisions (M)
-------------------------------------------------------------------------------

library IEEE;
use     IEEE.STD_LOGIC_1164.ALL;
use     IEEE.NUMERIC_STD.ALL;

package RV_pkg is

  -- ===========================================================================
  -- RISC-V Opcodes (RV32I)
  -- ===========================================================================
  constant OPC_LUI      : bit_vector(6 downto 0) := "0110111";
  constant OPC_AUIPC    : bit_vector(6 downto 0) := "0010111";
  constant OPC_JAL      : bit_vector(6 downto 0) := "1101111";
  constant OPC_JALR     : bit_vector(6 downto 0) := "1100111";
  constant OPC_BRANCH   : bit_vector(6 downto 0) := "1100011";
  constant OPC_LOAD     : bit_vector(6 downto 0) := "0000011";
  constant OPC_STORE    : bit_vector(6 downto 0) := "0100011";
  constant OPC_OP_IMM   : bit_vector(6 downto 0) := "0010011";
  constant OPC_OP       : bit_vector(6 downto 0) := "0110011";
  constant OPC_MISC_MEM : bit_vector(6 downto 0) := "0001111";
  constant OPC_SYSTEM   : bit_vector(6 downto 0) := "1110011";

  -- RV32I Funct3
  constant F3_ADD_SUB   : bit_vector(2 downto 0) := "000";
  constant F3_ADD       : bit_vector(2 downto 0) := "000";
  constant F3_SLL       : bit_vector(2 downto 0) := "001";
  constant F3_SLT       : bit_vector(2 downto 0) := "010";
  constant F3_SLTU      : bit_vector(2 downto 0) := "011";
  constant F3_XOR       : bit_vector(2 downto 0) := "100";
  constant F3_SRL_SRA   : bit_vector(2 downto 0) := "101";
  constant F3_OR        : bit_vector(2 downto 0) := "110";
  constant F3_AND       : bit_vector(2 downto 0) := "111";
  
  -- RV32I Funct7
  constant F7_DEFAULT   : bit_vector(6 downto 0) := "0000000";
  constant F7_ALT       : bit_vector(6 downto 0) := "0100000";
  constant F7_MULDIV    : bit_vector(6 downto 0) := "0000001"; -- M extension (Zmmul : the multiplications)

  -- M extension Funct3 (OPC_OP, F7_MULDIV) : bit 2 = 0 for the
  -- multiplications (Zmmul)
  constant F3_MUL       : bit_vector(2 downto 0) := "000";
  constant F3_MULH      : bit_vector(2 downto 0) := "001";
  constant F3_MULHSU    : bit_vector(2 downto 0) := "010";
  constant F3_MULHU     : bit_vector(2 downto 0) := "011";
  constant F3_DIV       : bit_vector(2 downto 0) := "100";
  constant F3_DIVU      : bit_vector(2 downto 0) := "101";
  constant F3_REM       : bit_vector(2 downto 0) := "110";
  constant F3_REMU      : bit_vector(2 downto 0) := "111";

  -- RV32I Funct3 (Branch)
  constant F3_BEQ       : bit_vector(2 downto 0) := "000";
  constant F3_BNE       : bit_vector(2 downto 0) := "001";
  constant F3_BLT       : bit_vector(2 downto 0) := "100";
  constant F3_BGE       : bit_vector(2 downto 0) := "101";
  constant F3_BLTU      : bit_vector(2 downto 0) := "110";
  constant F3_BGEU      : bit_vector(2 downto 0) := "111";
  
  -- RV32I Funct3 (Load/Store)
  constant F3_LB        : bit_vector(2 downto 0) := "000";
  constant F3_LH        : bit_vector(2 downto 0) := "001";
  constant F3_LW        : bit_vector(2 downto 0) := "010";
  constant F3_LBU       : bit_vector(2 downto 0) := "100";
  constant F3_LHU       : bit_vector(2 downto 0) := "101";
  constant F3_SB        : bit_vector(2 downto 0) := "000";
  constant F3_SH        : bit_vector(2 downto 0) := "001";
  constant F3_SW        : bit_vector(2 downto 0) := "010";

  -- RV32I Funct3 (System)
  constant F3_PRIV      : bit_vector(2 downto 0) := "000";
  constant F3_CSRRW     : bit_vector(2 downto 0) := "001";
  constant F3_CSRRS     : bit_vector(2 downto 0) := "010";
  constant F3_CSRRC     : bit_vector(2 downto 0) := "011";
  constant F3_CSRRWI    : bit_vector(2 downto 0) := "101";
  constant F3_CSRRSI    : bit_vector(2 downto 0) := "110";
  constant F3_CSRRCI    : bit_vector(2 downto 0) := "111";

  -- RV32I System Instructions (Funct12)
  constant F12_ECALL    : bit_vector(11 downto 0) := "000000000000";
  constant F12_EBREAK   : bit_vector(11 downto 0) := "000000000001";
  constant F12_MRET     : bit_vector(11 downto 0) := "001100000010";
  constant F12_WFI      : bit_vector(11 downto 0) := "000100000101";
  constant F12_DRET     : bit_vector(11 downto 0) := "011110110010"; -- Debug Spec : return from debug mode

  -- ===========================================================================
  -- RISC-V Compressed Opcodes (RV32C)
  -- ===========================================================================
  constant OPC_C0       : bit_vector(1 downto 0) := "00";
  constant OPC_C1       : bit_vector(1 downto 0) := "01";
  constant OPC_C2       : bit_vector(1 downto 0) := "10";

  -- RV32C Funct3 (Selection)
  constant F3_C_ADDI4SPN : bit_vector(2 downto 0) := "000";
  constant F3_C_LW       : bit_vector(2 downto 0) := "010";
  constant F3_C_SW       : bit_vector(2 downto 0) := "110";
  constant F3_C_ADDI     : bit_vector(2 downto 0) := "000";
  constant F3_C_JAL      : bit_vector(2 downto 0) := "001";
  constant F3_C_LI       : bit_vector(2 downto 0) := "010";
  constant F3_C_LUI      : bit_vector(2 downto 0) := "011";
  constant F3_C_MISC_ALU : bit_vector(2 downto 0) := "100";
  constant F3_C_J        : bit_vector(2 downto 0) := "101";
  constant F3_C_BEQZ     : bit_vector(2 downto 0) := "110";
  constant F3_C_BNEZ     : bit_vector(2 downto 0) := "111";
  constant F3_C_SLLI     : bit_vector(2 downto 0) := "000";
  constant F3_C_LWSP     : bit_vector(2 downto 0) := "010";
  constant F3_C_JR_MV    : bit_vector(2 downto 0) := "100";
  constant F3_C_SWSP     : bit_vector(2 downto 0) := "110";

  -- ===========================================================================
  -- RISC-V Bit Manipulation (RV32B: Zba, Zbb, Zbc, Zbs)
  -- ===========================================================================
  -- Zba (Address generation)
  constant F3_SH1ADD    : bit_vector(2 downto 0) := "010";
  constant F3_SH2ADD    : bit_vector(2 downto 0) := "100";
  constant F3_SH3ADD    : bit_vector(2 downto 0) := "110";
  constant F7_ZBA       : bit_vector(6 downto 0) := "0100000";

  -- Zbb (Basic bit-manip)
  constant F3_ANDN      : bit_vector(2 downto 0) := "111";
  constant F3_ORN       : bit_vector(2 downto 0) := "110";
  constant F3_XNOR      : bit_vector(2 downto 0) := "100";
  constant F7_ZBB       : bit_vector(6 downto 0) := "0100000";

  constant F3_MAX       : bit_vector(2 downto 0) := "110";
  constant F3_MAXU      : bit_vector(2 downto 0) := "111";
  constant F3_MIN       : bit_vector(2 downto 0) := "100";
  constant F3_MINU      : bit_vector(2 downto 0) := "101";
  constant F7_MINMAX    : bit_vector(6 downto 0) := "0000101";

  -- ===========================================================================
  -- RISC-V CSR Addresses (Machine Level)
  -- ===========================================================================

  -- Machine Information Registers
  constant CSR_MVENDORID  : std_logic_vector(11 downto 0) := x"F11";
  constant CSR_MARCHID    : std_logic_vector(11 downto 0) := x"F12";
  constant CSR_MIMPID     : std_logic_vector(11 downto 0) := x"F13";
  constant CSR_MHARTID    : std_logic_vector(11 downto 0) := x"F14";
  constant CSR_MCONFIGPTR : std_logic_vector(11 downto 0) := x"F15";

  -- Machine Trap Setup
  constant CSR_MSTATUS    : std_logic_vector(11 downto 0) := x"300";
  constant CSR_MISA       : std_logic_vector(11 downto 0) := x"301";
  constant CSR_MEDELEG    : std_logic_vector(11 downto 0) := x"302";
  constant CSR_MIDELEG    : std_logic_vector(11 downto 0) := x"303";
  constant CSR_MIE        : std_logic_vector(11 downto 0) := x"304";
  constant CSR_MTVEC      : std_logic_vector(11 downto 0) := x"305";
  constant CSR_MCOUNTEREN : std_logic_vector(11 downto 0) := x"306";

  constant CSR_MSTATUSH   : std_logic_vector(11 downto 0) := x"310";
  constant CSR_MEDELEGH   : std_logic_vector(11 downto 0) := x"312";

  -- Machine Trap Handling
  constant CSR_MSCRATCH   : std_logic_vector(11 downto 0) := x"340";
  constant CSR_MEPC       : std_logic_vector(11 downto 0) := x"341";
  constant CSR_MCAUSE     : std_logic_vector(11 downto 0) := x"342";
  constant CSR_MTVAL      : std_logic_vector(11 downto 0) := x"343";
  constant CSR_MIP        : std_logic_vector(11 downto 0) := x"344";

  -- mcause values : Interrupt (bit 31) and Exception Code
  constant MCAUSE_INST_MISALIGNED  : std_logic_vector(31 downto 0) := x"00000000"; -- Exception 0  : instruction address misaligned (jump, taken branch)
  constant MCAUSE_ILLEGAL          : std_logic_vector(31 downto 0) := x"00000002"; -- Exception 2  : illegal instruction
  constant MCAUSE_BREAKPOINT       : std_logic_vector(31 downto 0) := x"00000003"; -- Exception 3  : breakpoint
  constant MCAUSE_LOAD_MISALIGNED  : std_logic_vector(31 downto 0) := x"00000004"; -- Exception 4  : load address misaligned
  constant MCAUSE_STORE_MISALIGNED : std_logic_vector(31 downto 0) := x"00000006"; -- Exception 6  : store address misaligned
  constant MCAUSE_ECALL_M          : std_logic_vector(31 downto 0) := x"0000000B"; -- Exception 11 : environment call from M-mode
  constant MCAUSE_M_TIMER_INT      : std_logic_vector(31 downto 0) := x"80000007"; -- Interrupt 7  : machine timer interrupt
  constant MCAUSE_M_EXT_INT        : std_logic_vector(31 downto 0) := x"8000000B"; -- Interrupt 11 : machine external interrupt

  -- Trigger Module (Debug Spec, Sdtrig)
  constant CSR_TSELECT    : std_logic_vector(11 downto 0) := x"7A0";
  constant CSR_TDATA1     : std_logic_vector(11 downto 0) := x"7A1";
  constant CSR_TDATA2     : std_logic_vector(11 downto 0) := x"7A2";
  constant CSR_TDATA3     : std_logic_vector(11 downto 0) := x"7A3";
  constant CSR_TINFO      : std_logic_vector(11 downto 0) := x"7A4";

  -- Debug Mode Registers (Debug Spec, Sdext : debug mode only)
  constant CSR_DCSR       : std_logic_vector(11 downto 0) := x"7B0";
  constant CSR_DPC        : std_logic_vector(11 downto 0) := x"7B1";
  constant CSR_DSCRATCH0  : std_logic_vector(11 downto 0) := x"7B2";
  constant CSR_DSCRATCH1  : std_logic_vector(11 downto 0) := x"7B3";

  -- ===========================================================================
  -- Instruction encoders (rd / rs1 / rs2 : register numbers, imm : 12 bits,
  -- signed -2048..2047 or a CSR number 0..4095)
  -- ===========================================================================
  function rv_i_type(imm    : integer;
                     rs1    : natural;
                     funct3 : bit_vector(2 downto 0);
                     rd     : natural;
                     opcode : bit_vector(6 downto 0)) return std_logic_vector;

  function rv_s_type(imm    : integer;
                     rs2    : natural;
                     rs1    : natural;
                     funct3 : bit_vector(2 downto 0);
                     opcode : bit_vector(6 downto 0)) return std_logic_vector;

end RV_pkg;

package body RV_pkg is

  function rv_i_type(imm    : integer;
                     rs1    : natural;
                     funct3 : bit_vector(2 downto 0);
                     rd     : natural;
                     opcode : bit_vector(6 downto 0)) return std_logic_vector is
  begin
    return std_logic_vector(to_unsigned(imm mod 2**12, 12)) &
           std_logic_vector(to_unsigned(rs1,  5))           &
           to_stdlogicvector(funct3)                        &
           std_logic_vector(to_unsigned(rd ,  5))           &
           to_stdlogicvector(opcode);
  end function rv_i_type;

  function rv_s_type(imm    : integer;
                     rs2    : natural;
                     rs1    : natural;
                     funct3 : bit_vector(2 downto 0);
                     opcode : bit_vector(6 downto 0)) return std_logic_vector is
    constant IMM12 : std_logic_vector(11 downto 0) := std_logic_vector(to_unsigned(imm mod 2**12, 12));
  begin
    return IMM12(11 downto 5)                     &
           std_logic_vector(to_unsigned(rs2,  5)) &
           std_logic_vector(to_unsigned(rs1,  5)) &
           to_stdlogicvector(funct3)              &
           IMM12(4 downto 0)                      &
           to_stdlogicvector(opcode);
  end function rv_s_type;

end package body RV_pkg;
