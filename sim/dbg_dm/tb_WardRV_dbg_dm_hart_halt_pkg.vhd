-------------------------------------------------------------------------------
-- Title      : WardRV Debug - Debug Module unit testbench
-- Project    :
-------------------------------------------------------------------------------
-- File       : tb_WardRV_dbg_dm_hart_halt_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario hart_halt of tb_WardRV_dbg_dm (NB_HART = 3)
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

package tb_WardRV_dbg_dm_hart_halt_pkg is

  -- Halt and resume of one hart : the others keep their state and their requests,
  -- haltsum0
  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t);

end package tb_WardRV_dbg_dm_hart_halt_pkg;

package body tb_WardRV_dbg_dm_hart_halt_pkg is

  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t) is
  begin
    dmi_write(clk, ini, tgt, DM_DMCONTROL, x"00000001");

    log(ID_LOG_HDR, "Halt hart 1 alone", C_TB_SCOPE);
    dmi_write(clk, ini, tgt, DM_DMCONTROL, dmcontrol(1, HALTREQ));
    for h in 0 to 2 loop
      check_value(tgt.hart_req(h).haltreq = '1', h = 1, ERROR, "haltreq of hart " & integer'image(h), C_TB_SCOPE);
    end loop;
    hart_write(clk, ini, tgt, DBG_HALTED, hart => 1);
    dmi_check (clk, ini, tgt, DM_DMSTATUS, x"004C03A3", "dmstatus of hart 1 : halted");
    dmi_check (clk, ini, tgt, DM_HALTSUM0, x"00000002", "haltsum0 : hart 1");
    check_dmstatus(clk, ini, tgt, 0, x"004C0CA3", "running");
    check_value(tgt.hart_req(1).haltreq, '1', ERROR, "haltreq of hart 1 kept by a write for hart 0", C_TB_SCOPE);
    check_dmstatus(clk, ini, tgt, 1, x"004C03A3", "halted");
    check_value(tgt.hart_req(1).haltreq, '0', ERROR, "haltreq of hart 1 cleared", C_TB_SCOPE);

    log(ID_LOG_HDR, "Halt harts 0 and 2", C_TB_SCOPE);
    hart_write(clk, ini, tgt, DBG_HALTED, hart => 0);
    hart_write(clk, ini, tgt, DBG_HALTED, hart => 2);
    dmi_check (clk, ini, tgt, DM_HALTSUM0, x"00000007", "haltsum0 : 3 harts");

    log(ID_LOG_HDR, "Resume hart 2 alone", C_TB_SCOPE);
    dmi_write (clk, ini, tgt, DM_DMCONTROL, dmcontrol(2, RESUMEREQ));
    hart_check(clk, ini, tgt, DBG_RESUME, x"00000000", "RESUME of hart 0", 0);
    hart_check(clk, ini, tgt, DBG_RESUME, x"00000000", "RESUME of hart 1", 1);
    hart_check(clk, ini, tgt, DBG_RESUME, x"00000001", "RESUME of hart 2", 2);
    dmi_check (clk, ini, tgt, DM_DMSTATUS, x"004C03A3", "dmstatus of hart 2 : halted, no resumeack yet");
    hart_write(clk, ini, tgt, DBG_RESUMING, hart => 2);
    dmi_check (clk, ini, tgt, DM_DMSTATUS, x"004F0CA3", "dmstatus of hart 2 : running, resumeack");
    dmi_check (clk, ini, tgt, DM_HALTSUM0, x"00000003", "haltsum0 : harts 0 and 1");
    check_dmstatus(clk, ini, tgt, 0, x"004C03A3", "halted, no resumeack");
    check_dmstatus(clk, ini, tgt, 1, x"004C03A3", "halted, no resumeack");
  end procedure;

end package body tb_WardRV_dbg_dm_hart_halt_pkg;
