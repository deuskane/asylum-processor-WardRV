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
-- 2026-12-21  1.9      mrosiere Function expand_c : the 32-bit instruction of a
--                               compressed instruction (C : Zca)
-- 2026-12-21  1.10     mrosiere Function reads_rs2 (the FSM reads rs2 when the
--                               instruction arrives, or in S_RS2)
-- 2026-12-22  1.11     mrosiere ALU_SRC_B_ZERO (CSRRW / CSRRWI) ; ALU_SRC_B_CSR
--                               is ALU_SRC_B_RS2 (the CSR is read in rs2_r)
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
  constant ALU_SRC_B_RS2     : std_logic_vector(1 downto 0) := "00"; -- rs2_r : rs2, or the value of the CSR
  constant ALU_SRC_B_IMM     : std_logic_vector(1 downto 0) := "01"; -- Immediate of the instruction
  constant ALU_SRC_B_IMM_4   : std_logic_vector(1 downto 0) := "10";
  constant ALU_SRC_B_ZERO    : std_logic_vector(1 downto 0) := "11"; -- 0 : the result is the source A (CSRRW / CSRRWI)
  constant ALU_SRC_B_CSR     : std_logic_vector(1 downto 0) := ALU_SRC_B_RS2; -- Value of the CSR (read in rs2_r : S_CSR)


  -- PC Source Selection
  --type pc_sel_t is (PC_SEL_NEXT, PC_SEL_BRANCH, PC_SEL_JUMP);
  subtype  pc_sel_t is std_logic_vector(1 downto 0);
  constant PC_SEL_NEXT     : std_logic_vector(1 downto 0) := "00"; -- PC + 4
  constant PC_SEL_BRANCH   : std_logic_vector(1 downto 0) := "10"; -- Branch (target in alu_res_r when it is taken)
  constant PC_SEL_JUMP     : std_logic_vector(1 downto 0) := "11"; -- JAL, JALR, MRET (target in alu_res_r)
  
  -- RD Source Selection (for writeback)
  --type rd_src_t is (RD_SRC_ALU, RD_SRC_MEM, RD_SRC_PC_PLUS4);
  subtype  rd_src_t is std_logic_vector(1 downto 0);
  constant RD_SRC_ALU      : std_logic_vector(1 downto 0) := "00"; -- ALU result, data of a load (alu_res_r)
  constant RD_SRC_CMP      : std_logic_vector(1 downto 0) := "01"; -- Result of the comparison (SLT, SLTU, SLTI, SLTIU)
  constant RD_SRC_PC_PLUS4 : std_logic_vector(1 downto 0) := "10"; -- JAL, JALR
  constant RD_SRC_CSR      : std_logic_vector(1 downto 0) := "11"; -- CSR instructions

  -- '1' when the instruction reads rs1 : JALR, branches, loads, stores, the
  -- arithmetic and logic instructions, CSRRW / CSRRS / CSRRC (with Zicsr). In
  -- the others (LUI, AUIPC, JAL, CSR immediate forms ...) the bits 19..15 are
  -- not a register.
  function reads_rs1(inst : std_logic_vector(31 downto 0); zicsr : boolean) return std_logic;

  -- '1' when the instruction reads rs2 : branches, stores, the arithmetic and
  -- logic instructions between registers (multiplications and divisions
  -- included). In the others the bits 24..20 are not a register.
  function reads_rs2(inst : std_logic_vector(31 downto 0)) return std_logic;

  -- '1' when the instruction is not an encoding of RV32I, Zicsr, of the
  -- privileged instructions of WardRV (ECALL, EBREAK, MRET, WFI, DRET), with
  -- zmmul or m of the multiplications (MUL, MULH, MULHSU, MULHU), with m of
  -- the divisions (DIV, DIVU, REM, REMU) : an other opcode (A, F, a
  -- compressed instruction : bits 1..0 /= 11, the word 0), a reserved funct3
  -- / funct7, FENCE.I (Zifencei). The address of a CSR is checked by the CSR
  -- units, DRET outside the debug mode by the FSM.
  function is_illegal(inst : std_logic_vector(31 downto 0); zmmul : boolean; m : boolean) return std_logic;

  -- C (Zca) : the 32-bit instruction of a compressed instruction (16 bits,
  -- bits 1..0 /= 11), as in the table 'RVC instruction set listings' of the
  -- unprivileged spec. A reserved encoding (the word 0, C.ADDI4SPN /
  -- C.ADDI16SP / C.LUI with an immediate 0, C.LWSP rd = x0, C.JR rs1 = x0, a
  -- shift with shamt(5) = 1) or an instruction of an other extension (F, D,
  -- Zcb, RV64) gives the word 0 : an illegal instruction. The hints (rd = x0)
  -- are legal : they write x0.
  function expand_c(c : std_logic_vector(15 downto 0)) return std_logic_vector;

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

  function reads_rs2(inst : std_logic_vector(31 downto 0)) return std_logic is
    constant opcode : bit_vector(6 downto 0) := to_bitvector(inst(6 downto 0));
  begin
    case opcode is
      when OPC_BRANCH | OPC_STORE | OPC_OP =>
        return '1';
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

  function expand_c(c : std_logic_vector(15 downto 0)) return std_logic_vector is
    constant i      : bit_vector(15 downto 0) := to_bitvector(c);
    constant quad   : bit_vector( 1 downto 0) := i( 1 downto  0);
    constant funct3 : bit_vector( 2 downto 0) := i(15 downto 13);
    constant X0     : bit_vector( 4 downto 0) := "00000";
    constant X1     : bit_vector( 4 downto 0) := "00001";           -- ra
    constant X2     : bit_vector( 4 downto 0) := "00010";           -- sp
    constant ILLEGAL: bit_vector(31 downto 0) := (others => '0');
    -- Registers : rd / rs1 (bits 11..7), rs2 (bits 6..2), rd' / rs1' (bits
    -- 9..7) and rd' / rs2' (bits 4..2) are x8 to x15
    constant rd     : bit_vector( 4 downto 0) := i(11 downto 7);
    constant rs2    : bit_vector( 4 downto 0) := i( 6 downto 2);
    constant rs1p   : bit_vector( 4 downto 0) := "01" & i(9 downto 7);
    constant rs2p   : bit_vector( 4 downto 0) := "01" & i(4 downto 2);
    -- Immediates (12 bits, sign extended or zero extended)
    constant imm6   : bit_vector(11 downto 0) := bit_vector'(11 downto 5 => i(12)) & i(6 downto 2);                   -- C.ADDI, C.LI, C.ANDI : imm[5|4:0]
    constant shamt  : bit_vector(11 downto 0) := "0000000" & i(6 downto 2);                                -- shamt[4:0] (shamt[5] = i(12) is reserved)
    constant uimm_w : bit_vector(11 downto 0) := "00000" & i(5) & i(12 downto 10) & i(6) & "00";           -- C.LW, C.SW : uimm[6|5:3|2]
    constant uimm_lsp: bit_vector(11 downto 0):= "0000" & i(3 downto 2) & i(12) & i(6 downto 4) & "00";    -- C.LWSP : uimm[7:6|5|4:2]
    constant uimm_ssp: bit_vector(11 downto 0):= "0000" & i(8 downto 7) & i(12 downto 9) & "00";           -- C.SWSP : uimm[7:6|5:2]
    constant uimm_4spn:bit_vector(11 downto 0):= "00" & i(10 downto 7) & i(12 downto 11) & i(5) & i(6) & "00"; -- C.ADDI4SPN : nzuimm[9:6|5:4|3|2]
    constant imm_16sp: bit_vector(11 downto 0):= bit_vector'(11 downto 9 => i(12)) & i(4 downto 3) & i(5) & i(2) & i(6) & "0000"; -- C.ADDI16SP : nzimm[9|8:7|6|5|4]
    -- C.J, C.JAL : offset[11|10|9:8|7|6|5|4|3:1], as bits 31..12 of a JAL
    constant imm_j  : bit_vector(19 downto 0) := i(12) & i(8) & i(10 downto 9) & i(6) & i(7) & i(2) & i(11) & i(5 downto 3) &
                                                 i(12) & bit_vector'(7 downto 0 => i(12));
    -- C.BEQZ, C.BNEZ : offset[8|7:6|5|4:3|2:1], as bits 31..25 and 11..7 of a branch
    constant imm_b_hi : bit_vector(6 downto 0) := bit_vector'(6 downto 3 => i(12)) & i(6 downto 5) & i(2);
    constant imm_b_lo : bit_vector(4 downto 0) := i(11 downto 10) & i(4 downto 3) & i(12);

    -- The formats of the 32-bit instructions (d : rd, s1 : rs1, s2 : rs2)
    function i_type(imm : bit_vector(11 downto 0); s1 : bit_vector(4 downto 0); f3 : bit_vector(2 downto 0);
                    d   : bit_vector( 4 downto 0); opc : bit_vector(6 downto 0)) return bit_vector is
    begin
      return imm & s1 & f3 & d & opc;
    end function;
    function s_type(imm : bit_vector(11 downto 0); s2 : bit_vector(4 downto 0); s1 : bit_vector(4 downto 0);
                    f3  : bit_vector( 2 downto 0)) return bit_vector is
    begin
      return imm(11 downto 5) & s2 & s1 & f3 & imm(4 downto 0) & OPC_STORE;
    end function;
    function r_type(f7  : bit_vector( 6 downto 0); s2 : bit_vector(4 downto 0); s1 : bit_vector(4 downto 0);
                    f3  : bit_vector( 2 downto 0); d  : bit_vector(4 downto 0)) return bit_vector is
    begin
      return f7 & s2 & s1 & f3 & d & OPC_OP;
    end function;

    variable r      : bit_vector(31 downto 0);
  begin
    r := ILLEGAL;
    case quad is
      -- Quadrant 0 : C.ADDI4SPN, C.LW, C.SW
      when OPC_C0 =>
        case funct3 is
          when "000" =>                                                         -- C.ADDI4SPN : addi rd', sp, nzuimm
            if uimm_4spn /= x"000" then
              r := i_type(uimm_4spn, X2, F3_ADD, rs2p, OPC_OP_IMM);
            end if;
          when "010" => r := i_type(uimm_w, rs1p, F3_LW, rs2p, OPC_LOAD);       -- C.LW : lw rd', uimm(rs1')
          when "110" => r := s_type(uimm_w, rs2p, rs1p, F3_SW);                 -- C.SW : sw rs2', uimm(rs1')
          when others => null;                                                  -- C.FLD, C.FLW, C.FSD, C.FSW, Zcb
        end case;

      -- Quadrant 1 : immediates, jumps, branches, arithmetic on rd'
      when OPC_C1 =>
        case funct3 is
          when "000" => r := i_type(imm6, rd, F3_ADD, rd, OPC_OP_IMM);          -- C.ADDI (C.NOP) : addi rd, rd, imm
          when "001" | "101" =>                                                 -- C.JAL : jal ra, offset ; C.J : jal x0, offset
            r := imm_j & (X1 and bit_vector'(4 downto 0 => not i(15))) & OPC_JAL;
          when "010" => r := i_type(imm6, X0, F3_ADD, rd, OPC_OP_IMM);          -- C.LI : addi rd, x0, imm
          when "011" =>
            if rd = X2 then                                                     -- C.ADDI16SP : addi sp, sp, nzimm
              if imm_16sp /= x"000" then
                r := i_type(imm_16sp, X2, F3_ADD, X2, OPC_OP_IMM);
              end if;
            elsif imm6 /= x"000" then                                           -- C.LUI : lui rd, nzimm
              r := bit_vector'(19 downto 5 => i(12)) & i(6 downto 2) & rd & OPC_LUI;
            end if;
          when "100" =>
            case i(11 downto 10) is
              when "00" | "01" =>                                               -- C.SRLI, C.SRAI : srli / srai rd', rd', shamt
                if i(12) = '0' then
                  r := i_type(shamt or bit_vector'('0' & i(10) & "0000000000"), rs1p, F3_SRL_SRA, rs1p, OPC_OP_IMM);
                end if;
              when "10" => r := i_type(imm6, rs1p, F3_AND, rs1p, OPC_OP_IMM);   -- C.ANDI : andi rd', rd', imm
              when others =>                                                    -- C.SUB, C.XOR, C.OR, C.AND : op rd', rd', rs2'
                if i(12) = '0' then
                  case i(6 downto 5) is
                    when "00"   => r := r_type(F7_ALT,     rs2p, rs1p, F3_ADD_SUB, rs1p);
                    when "01"   => r := r_type(F7_DEFAULT, rs2p, rs1p, F3_XOR,     rs1p);
                    when "10"   => r := r_type(F7_DEFAULT, rs2p, rs1p, F3_OR,      rs1p);
                    when others => r := r_type(F7_DEFAULT, rs2p, rs1p, F3_AND,     rs1p);
                  end case;
                end if;                                                         -- C.SUBW, C.ADDW (RV64), Zcb
            end case;
          when others =>                                                        -- C.BEQZ, C.BNEZ : beq / bne rs1', x0, offset
            r := imm_b_hi & X0 & rs1p & "00" & i(13) & imm_b_lo & OPC_BRANCH;
        end case;

      -- Quadrant 2 : C.SLLI, stack pointer loads / stores, register moves,
      -- indirect jumps, C.EBREAK
      when OPC_C2 =>
        case funct3 is
          when "000" =>                                                         -- C.SLLI : slli rd, rd, shamt
            if i(12) = '0' then
              r := i_type(shamt, rd, F3_SLL, rd, OPC_OP_IMM);
            end if;
          when "010" =>                                                         -- C.LWSP : lw rd, uimm(sp)
            if rd /= X0 then
              r := i_type(uimm_lsp, X2, F3_LW, rd, OPC_LOAD);
            end if;
          when "100" =>
            if rs2 /= X0 then
              if i(12) = '0' then
                r := r_type(F7_DEFAULT, rs2, X0, F3_ADD, rd);                   -- C.MV : add rd, x0, rs2
              else
                r := r_type(F7_DEFAULT, rs2, rd, F3_ADD, rd);                   -- C.ADD : add rd, rd, rs2
              end if;
            elsif rd /= X0 then                                                 -- C.JR : jalr x0, 0(rs1) ; C.JALR : jalr ra, 0(rs1)
              r := i_type(x"000", rd, "000", X1 and bit_vector'(4 downto 0 => i(12)), OPC_JALR);
            elsif i(12) = '1' then                                              -- C.EBREAK
              r := i_type(F12_EBREAK, X0, F3_PRIV, X0, OPC_SYSTEM);
            end if;
          when "110" => r := s_type(uimm_ssp, rs2, X2, F3_SW);                  -- C.SWSP : sw rs2, uimm(sp)
          when others => null;                                                  -- C.FLDSP, C.FLWSP, C.FSDSP, C.FSWSP
        end case;

      when others =>                                                            -- 32-bit instruction : not compressed
        null;
    end case;
    return to_stdlogicvector(r);
  end function;

end package body;