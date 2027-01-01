-------------------------------------------------------------------------------
-- Title      : WardRV Debug - Debug Module unit testbench
-- Project    :
-------------------------------------------------------------------------------
-- File       : tb_WardRV_dbg_dm_hart_command_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario hart_command of tb_WardRV_dbg_dm (NB_HART = 3)
-------------------------------------------------------------------------------
-- Copyright (c) 2027
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2027-01-01  1.0      mrosiere Created
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library uvvm_util;
context uvvm_util.uvvm_util_context;

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.WardRV_debug_pkg.all;

use     work.tb_WardRV_dbg_dm_bfm_pkg.all;

package tb_WardRV_dbg_dm_hart_command_pkg is

  -- An abstract command is executed by the selected hart only, and only this
  -- hart ends it. Hart 1 runs, then halts during a command of hart 2
  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t);

end package tb_WardRV_dbg_dm_hart_command_pkg;

package body tb_WardRV_dbg_dm_hart_command_pkg is

  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t) is
    variable v_cs : std_logic_vector(32-1 downto 0);
  begin
    dmi_write (clk, ini, tgt, DM_DMCONTROL, x"00000001");
    hart_write(clk, ini, tgt, DBG_HALTED, hart => 0);
    hart_write(clk, ini, tgt, DBG_HALTED, hart => 2);

    log(ID_LOG_HDR, "Hart 1 selected, running : cmderr 4, no GO for the halted harts", C_TB_SCOPE);
    dmi_write   (clk, ini, tgt, DM_DMCONTROL, dmcontrol(1));
    dmi_write   (clk, ini, tgt, DM_COMMAND, CMD_READ or x"00001005");
    hart_check  (clk, ini, tgt, DBG_GO, x"00000000", "GO of hart 0", 0);
    hart_check  (clk, ini, tgt, DBG_GO, x"00000000", "GO of hart 2", 2);
    check_cmderr(clk, ini, tgt, CMDERR_HALTRESUME, "hart 1 running");

    log(ID_LOG_HDR, "Hart 2 : read x5, hart 1 halts during the command", C_TB_SCOPE);
    dmi_write    (clk, ini, tgt, DM_DMCONTROL, dmcontrol(2));
    dmi_write    (clk, ini, tgt, DM_COMMAND, CMD_READ or x"00001005");
    hart_check   (clk, ini, tgt, DBG_GO, x"00000000", "GO of hart 0", 0);
    hart_check   (clk, ini, tgt, DBG_GO, x"00000000", "GO of hart 1", 1);
    check_program(clk, ini, tgt, (SW_X5_DATA0, NOP, NOP, NOP, EBREAK), "hart 2 : read x5", 2);
    hart_write   (clk, ini, tgt, DBG_DATA, x"CAFE0002", hart => 2);
    hart_write   (clk, ini, tgt, DBG_HALTED, hart => 1);
    dmi_access   (clk, ini, tgt, '0', DM_ABSTRACTCS, x"00000000", v_cs);
    check_value  (v_cs(12), '1', ERROR, "abstractcs.busy : hart 1 does not end the command of hart 2", C_TB_SCOPE);
    end_command  (clk, ini, tgt, CMDERR_NONE, "hart 2 : read x5", 2);
    dmi_check    (clk, ini, tgt, DM_DATA0   , x"CAFE0002", "data0 written by hart 2");
    dmi_check    (clk, ini, tgt, DM_HALTSUM0, x"00000007", "haltsum0 : 3 harts");

    log(ID_LOG_HDR, "Hart 0 : exception in the command", C_TB_SCOPE);
    dmi_write   (clk, ini, tgt, DM_DMCONTROL, dmcontrol(0));
    dmi_write   (clk, ini, tgt, DM_COMMAND, CMD_READ or x"00000F14");
    hart_check  (clk, ini, tgt, DBG_GO, x"00000001", "GO of hart 0", 0);
    hart_check  (clk, ini, tgt, DBG_GO, x"00000000", "GO of hart 2", 2);
    hart_write  (clk, ini, tgt, DBG_EXCEPTION, hart => 0);
    hart_check  (clk, ini, tgt, DBG_GO, x"00000000", "GO of hart 0 cleared", 0);
    check_cmderr(clk, ini, tgt, CMDERR_EXCEPTION, "exception of hart 0");

    log(ID_LOG_HDR, "hartsel changed during a command (not allowed to a debugger) : its hart ends it", C_TB_SCOPE);
    dmi_write  (clk, ini, tgt, DM_DMCONTROL, dmcontrol(1));
    dmi_write  (clk, ini, tgt, DM_COMMAND, CMD_READ or x"00001005");
    dmi_write  (clk, ini, tgt, DM_DMCONTROL, dmcontrol(0));
    hart_check (clk, ini, tgt, DBG_GO, x"00000000", "GO of hart 0", 0);
    hart_check (clk, ini, tgt, DBG_GO, x"00000001", "GO of hart 1", 1);
    dmi_access (clk, ini, tgt, '0', DM_ABSTRACTCS, x"00000000", v_cs);
    check_value(v_cs(12), '1', ERROR, "abstractcs.busy : command of hart 1, hart 0 selected", C_TB_SCOPE);
    end_command(clk, ini, tgt, CMDERR_NONE, "hart 1, hart 0 selected", 1);
  end procedure;

end package body tb_WardRV_dbg_dm_hart_command_pkg;
