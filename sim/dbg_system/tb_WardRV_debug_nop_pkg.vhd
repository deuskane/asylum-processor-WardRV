-------------------------------------------------------------------------------
-- Title      : tb_WardRV_debug_nop_pkg
-- Project    : WardRV
-------------------------------------------------------------------------------
-- File       : tb_WardRV_debug_nop_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario nop of tb_WardRV_debug : in debug mode, an instruction
--              of the program buffer that would raise an exception is a NOP
--              (no register nor memory write), the program buffer goes on
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-12-20  1.0      mrosiere Created
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library uvvm_util;
context uvvm_util.uvvm_util_context;

library asylum_uvvm;
use     asylum_uvvm.jtag_bfm_pkg.all;

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.RV_pkg.all;
use     asylum.WardRV_debug_pkg.all;

use     work.WardRV_vips.all;
use     work.tb_WardRV_pkg.all;

use     work.tb_WardRV_debug_bfm_pkg.all;

package tb_WardRV_debug_nop_pkg is

  -- instruction that would raise an exception, in debug mode : NOP
  procedure run(signal jtag_if : inout t_jtag_if);

end package tb_WardRV_debug_nop_pkg;

package body tb_WardRV_debug_nop_pkg is

  constant ADD_ILLEGAL  : std_logic_vector(32-1 downto 0) := x"FEE707B3";  -- add a5, a4, a4 with funct7 = 0x7F : illegal
  constant CSRR_A5_800  : std_logic_vector(32-1 downto 0) := x"800027F3";  -- csrr a5, 0x800 : CSR that does not exist
  constant LD_A5_A4     : std_logic_vector(32-1 downto 0) := x"00073783";  -- ld a5, 0(a4) : illegal in RV32
  constant C_DATA       : std_logic_vector(32-1 downto 0) := x"80001100";
  constant C_DATA_4     : std_logic_vector(32-1 downto 0) := x"80001104";
  constant C_DATA_2     : std_logic_vector(32-1 downto 0) := x"80001102";  -- not aligned on a word
  constant C_A5         : std_logic_vector(32-1 downto 0) := x"12345678";

  procedure run(signal jtag_if : inout t_jtag_if) is
    variable v_data : std_logic_vector(32-1 downto 0);
  begin
    connect  (jtag_if);
    halt     (jtag_if);
    mem_write(jtag_if, C_DATA  , x"DEADBEEF");
    mem_write(jtag_if, C_DATA_4, x"CAFEF00D");
    reg_write(jtag_if, A5, C_A5);

    -- Register write of an illegal instruction, of a CSR read that does not
    -- exist, of a misaligned load : rd (a5) is not written
    mem_access(jtag_if, ADD_ILLEGAL, C_DATA);
    reg_check (jtag_if, A5, C_A5, "illegal instruction (funct7) : a5 not written");
    mem_access(jtag_if, CSRR_A5_800, C_DATA);
    reg_check (jtag_if, A5, C_A5, "CSR that does not exist : a5 not written");
    mem_access(jtag_if, LD_A5_A4   , C_DATA);
    reg_check (jtag_if, A5, C_A5, "ld (illegal in RV32) : a5 not written");
    mem_access(jtag_if, LW_A5_A4   , C_DATA_2);
    reg_check (jtag_if, A5, C_A5, "misaligned load : a5 not written");

    -- Misaligned store : no memory write
    mem_access(jtag_if, SW_A5_A4   , C_DATA_2);
    mem_read  (jtag_if, C_DATA  , v_data);
    check_value(v_data, x"DEADBEEF", ERROR, "misaligned store : word at 0x80001100 not written", C_TB_SCOPE);
    mem_read  (jtag_if, C_DATA_4, v_data);
    check_value(v_data, x"CAFEF00D", ERROR, "misaligned store : word at 0x80001104 not written", C_TB_SCOPE);

    -- The hart still runs the firmware after the program buffers
    run_for(jtag_if, 2 us, "after the NOPs");
  end procedure;

end package body tb_WardRV_debug_nop_pkg;
