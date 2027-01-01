-------------------------------------------------------------------------------
-- Title      : WardRV Debug - Debug Module unit testbench
-- Project    :
-------------------------------------------------------------------------------
-- File       : tb_WardRV_dbg_dm_hartsel_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario hartsel of tb_WardRV_dbg_dm (NB_HART = 3)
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

package tb_WardRV_dbg_dm_hartsel_pkg is

  -- dmcontrol.hartsel (WARL), dmstatus of each hart, hart 3 does not exist
  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t);

end package tb_WardRV_dbg_dm_hartsel_pkg;

package body tb_WardRV_dbg_dm_hartsel_pkg is

  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t) is
  begin
    dmi_write(clk, ini, tgt, DM_DMCONTROL, x"00000001");

    log(ID_LOG_HDR, "hartsel : 2 bits for 3 harts, hartselhi = 0, hasel = 0", C_TB_SCOPE);
    dmi_write(clk, ini, tgt, DM_DMCONTROL, x"07FFFFC1");
    dmi_check(clk, ini, tgt, DM_DMCONTROL, dmcontrol(3), "hartsel written with ones");

    log(ID_LOG_HDR, "Harts 0 to 2 exist, hart 3 does not", C_TB_SCOPE);
    for h in 0 to 2 loop
      check_dmstatus(clk, ini, tgt, h, x"004C0CA3", "running, havereset");
      dmi_check(clk, ini, tgt, DM_DMCONTROL, dmcontrol(h), "hartsel " & integer'image(h));
    end loop;
    check_dmstatus(clk, ini, tgt, 3, x"0040C0A3", "nonexistent, no other state");

    log(ID_LOG_HDR, "Requests and commands for hart 3 : no effect on the others", C_TB_SCOPE);
    dmi_write(clk, ini, tgt, DM_DMCONTROL, dmcontrol(3, HALTREQ or SETRESETHALTREQ or ACKHAVERESET));
    for h in 0 to 2 loop
      check_value(tgt.hart_req(h).haltreq     , '0', ERROR, "no haltreq to hart "      & integer'image(h), C_TB_SCOPE);
      check_value(tgt.hart_req(h).resethaltreq, '0', ERROR, "no resethaltreq to hart " & integer'image(h), C_TB_SCOPE);
    end loop;
    hart_write  (clk, ini, tgt, DBG_HALTED, hart => 0);
    dmi_write   (clk, ini, tgt, DM_COMMAND, CMD_READ or x"00001005");
    check_cmderr(clk, ini, tgt, CMDERR_HALTRESUME, "command, hart 3 selected");
    hart_check  (clk, ini, tgt, DBG_GO, x"00000000", "hart 0 : no GO", 0);
    check_dmstatus(clk, ini, tgt, 0, x"004C03A3", "halted, havereset not acknowledged");

    log(ID_LOG_HDR, "dmactive = 0 : hartsel 0", C_TB_SCOPE);
    dmi_write(clk, ini, tgt, DM_DMCONTROL, dmcontrol(2));
    dmi_write(clk, ini, tgt, DM_DMCONTROL, x"00020000");
    dmi_write(clk, ini, tgt, DM_DMCONTROL, x"00000001");
    dmi_check(clk, ini, tgt, DM_DMCONTROL, x"00000001", "hartsel reset by dmactive = 0");
  end procedure;

end package body tb_WardRV_dbg_dm_hartsel_pkg;
