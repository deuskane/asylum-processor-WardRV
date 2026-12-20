-------------------------------------------------------------------------------
-- Title      : tb_WardRV_debug_exception_pkg
-- Project    : WardRV
-------------------------------------------------------------------------------
-- File       : tb_WardRV_debug_exception_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario exception of tb_WardRV_debug : in debug mode, an
--              instruction of the abstract command or of the program buffer
--              that raises an exception is abandoned (no register nor memory
--              write), the core goes to the exception entry of the ROM and
--              the command ends with abstractcs.cmderr = 3 ; s0 is kept, the
--              next commands run
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-12-20  1.0      mrosiere Created (scenario nop)
-- 2026-12-20  1.1      mrosiere Scenario exception : cmderr 3 instead of a NOP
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

package tb_WardRV_debug_exception_pkg is

  -- exception in debug mode : cmderr 3, nothing written
  procedure run(signal jtag_if : inout t_jtag_if);

end package tb_WardRV_debug_exception_pkg;

package body tb_WardRV_debug_exception_pkg is

  constant ADD_ILLEGAL  : std_logic_vector(32-1 downto 0) := x"FEE707B3";  -- add a5, a4, a4 with funct7 = 0x7F : illegal
  constant CSRR_A5_800  : std_logic_vector(32-1 downto 0) := x"800027F3";  -- csrr a5, 0x800 : CSR that does not exist
  constant LD_A5_A4     : std_logic_vector(32-1 downto 0) := x"00073783";  -- ld a5, 0(a4) : illegal in RV32
  constant C_DATA       : std_logic_vector(32-1 downto 0) := x"80001100";
  constant C_DATA_4     : std_logic_vector(32-1 downto 0) := x"80001104";
  constant C_DATA_2     : std_logic_vector(32-1 downto 0) := x"80001102";  -- not aligned on a word
  constant C_A5         : std_logic_vector(32-1 downto 0) := x"12345678";
  constant C_S0         : std_logic_vector(32-1 downto 0) := x"5A5A0001";
  constant CSR_NONE     : natural := 16#800#;                                -- CSR that does not exist

  -- Program buffer (inst ; ebreak) run after the write of a4 (postexec) :
  -- the command ends with cmderr
  procedure progbuf_run(signal jtag_if : inout t_jtag_if;
                        inst : std_logic_vector; addr : std_logic_vector;
                        cmderr : std_logic_vector(2 downto 0); msg : string) is
  begin
    dmi_write   (jtag_if, DM_PROGBUF0, inst);
    dmi_write   (jtag_if, DM_PROGBUF1, rv_i_type(1, 0, F3_PRIV, 0, OPC_SYSTEM));   -- ebreak
    dmi_write   (jtag_if, DM_DATA0   , addr);
    dmi_write   (jtag_if, DM_COMMAND , std_logic_vector(to_unsigned(16#00270000# + A4, 32))); -- write a4, postexec
    wait_command(jtag_if, cmderr, msg);
  end procedure;

  procedure run(signal jtag_if : inout t_jtag_if) is
    variable v_data : std_logic_vector(32-1 downto 0);
  begin
    connect  (jtag_if);
    halt     (jtag_if);
    mem_write(jtag_if, C_DATA  , x"DEADBEEF");
    mem_write(jtag_if, C_DATA_4, x"CAFEF00D");
    reg_write(jtag_if, A5, C_A5);

    -- Program buffer : illegal instruction, CSR that does not exist, ld,
    -- misaligned load : cmderr 3, rd (a5) not written
    progbuf_run(jtag_if, ADD_ILLEGAL, C_DATA  , CMDERR_EXCEPTION, "illegal instruction (funct7)");
    reg_check  (jtag_if, A5, C_A5, "illegal instruction (funct7) : a5 not written");
    progbuf_run(jtag_if, CSRR_A5_800, C_DATA  , CMDERR_EXCEPTION, "CSR that does not exist");
    reg_check  (jtag_if, A5, C_A5, "CSR that does not exist : a5 not written");
    progbuf_run(jtag_if, LD_A5_A4   , C_DATA  , CMDERR_EXCEPTION, "ld (illegal in RV32)");
    reg_check  (jtag_if, A5, C_A5, "ld (illegal in RV32) : a5 not written");
    progbuf_run(jtag_if, LW_A5_A4   , C_DATA_2, CMDERR_EXCEPTION, "misaligned load");
    reg_check  (jtag_if, A5, C_A5, "misaligned load : a5 not written");

    -- Misaligned store : cmderr 3, no memory write
    progbuf_run(jtag_if, SW_A5_A4   , C_DATA_2, CMDERR_EXCEPTION, "misaligned store");
    mem_read   (jtag_if, C_DATA  , v_data);
    check_value(v_data, x"DEADBEEF", ERROR, "misaligned store : word at 0x80001100 not written", C_TB_SCOPE);
    mem_read   (jtag_if, C_DATA_4, v_data);
    check_value(v_data, x"CAFEF00D", ERROR, "misaligned store : word at 0x80001104 not written", C_TB_SCOPE);

    -- Abstract commands on a CSR that does not exist (what a debugger does to
    -- probe the CSRs) : cmderr 3 ; the write loads s0 before the exception,
    -- s0 of the program is kept (dscratch0)
    reg_write   (jtag_if, S0, C_S0);
    dmi_write   (jtag_if, DM_COMMAND, std_logic_vector(to_unsigned(16#00220000# + CSR_NONE, 32)));
    wait_command(jtag_if, CMDERR_EXCEPTION, "read of a CSR that does not exist");
    dmi_write   (jtag_if, DM_DATA0  , x"FFFF0000");
    dmi_write   (jtag_if, DM_COMMAND, std_logic_vector(to_unsigned(16#00230000# + CSR_NONE, 32)));
    wait_command(jtag_if, CMDERR_EXCEPTION, "write of a CSR that does not exist");
    reg_check   (jtag_if, S0, C_S0, "s0 kept after the exception");

    -- The hart still runs the firmware
    run_for(jtag_if, 2 us, "after the exceptions");
  end procedure;

end package body tb_WardRV_debug_exception_pkg;
