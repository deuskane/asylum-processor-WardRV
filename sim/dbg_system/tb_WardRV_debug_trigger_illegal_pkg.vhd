-------------------------------------------------------------------------------
-- Title      : tb_WardRV_debug_trigger_illegal_pkg
-- Project    : WardRV
-------------------------------------------------------------------------------
-- File       : tb_WardRV_debug_trigger_illegal_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario trigger_illegal of tb_WardRV_debug : a load trigger
--              does not fire on an illegal instruction of the LOAD opcode (ld
--              in RV32) whose address matches : the illegal instruction
--              exception is raised (priv spec 3.1.15 : an illegal
--              instruction makes no access)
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

package tb_WardRV_debug_trigger_illegal_pkg is

  -- load trigger on the address of an illegal ld : illegal instruction exception
  procedure run(signal jtag_if : inout t_jtag_if);

end package tb_WardRV_debug_trigger_illegal_pkg;

package body tb_WardRV_debug_trigger_illegal_pkg is

  constant LD_A5_A4     : std_logic_vector(32-1 downto 0) := x"00073783";  -- ld a5, 0(a4) : illegal in RV32
  constant J_SELF       : std_logic_vector(32-1 downto 0) := x"0000006F";  -- j .
  constant C_CODE       : std_logic_vector(32-1 downto 0) := x"80001200";  -- the ld
  constant C_DATA       : std_logic_vector(32-1 downto 0) := x"80001100";  -- address of the ld and of the trigger

  procedure run(signal jtag_if : inout t_jtag_if) is
  begin
    connect    (jtag_if);
    halt       (jtag_if);
    mem_write  (jtag_if, C_CODE, LD_A5_A4);
    mem_write  (jtag_if, std_logic_vector(unsigned(C_CODE) + 4), J_SELF);
    reg_write  (jtag_if, A4, C_DATA);
    -- Load trigger of the debugger (dmode 1, m, load) at C_DATA
    trigger_set(jtag_if, 1, x"68001041", C_DATA);

    -- The ld traps (mcause 2, mepc = the ld) : the handler of the firmware
    -- returns to it, it traps again ; the trigger never enters debug mode
    reg_write  (jtag_if, DPC, C_CODE);
    resume     (jtag_if, "ld at the address of the trigger");
    wait for 5 us;
    halt       (jtag_if, "ld at the address of the trigger");
    check_cause(jtag_if, DCSR_CAUSE_HALTREQ, "halted by haltreq, not by the load trigger");
    reg_check  (jtag_if, MCAUSE, x"00000002", "mcause : illegal instruction");
    reg_check  (jtag_if, MEPC  , C_CODE     , "mepc : the ld");
  end procedure;

end package body tb_WardRV_debug_trigger_illegal_pkg;
