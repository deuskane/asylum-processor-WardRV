-------------------------------------------------------------------------------
-- Title      : WardRV Debug - Debug Module unit testbench
-- Project    :
-------------------------------------------------------------------------------
-- File       : tb_WardRV_dbg_dm_hart_reset_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario hart_reset of tb_WardRV_dbg_dm (NB_HART = 3)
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

package tb_WardRV_dbg_dm_hart_reset_pkg is

  -- Reset of one hart (unavail, havereset, ackhavereset, resethaltreq) : the
  -- others stay halted, and the command of another hart continues
  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t);

end package tb_WardRV_dbg_dm_hart_reset_pkg;

package body tb_WardRV_dbg_dm_hart_reset_pkg is

  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t) is
    variable v_cs : std_logic_vector(32-1 downto 0);
  begin
    dmi_write(clk, ini, tgt, DM_DMCONTROL, x"00000001");
    for h in 0 to 2 loop
      hart_write(clk, ini, tgt, DBG_HALTED, hart => h);
      dmi_write (clk, ini, tgt, DM_DMCONTROL, dmcontrol(h, ACKHAVERESET));
    end loop;
    dmi_check(clk, ini, tgt, DM_HALTSUM0, x"00000007", "haltsum0 : 3 harts");

    log(ID_LOG_HDR, "Reset of hart 1", C_TB_SCOPE);
    ini.hart_rst_b(1) <= '0';
    wait for 100 ns;
    wait until rising_edge(clk);
    wait for 1 ns;
    dmi_check     (clk, ini, tgt, DM_HALTSUM0, x"00000005", "haltsum0 : harts 0 and 2");
    check_dmstatus(clk, ini, tgt, 1, x"004C30A3", "unavail, havereset");
    check_dmstatus(clk, ini, tgt, 0, x"004003A3", "halted, no reset");
    check_dmstatus(clk, ini, tgt, 2, x"004003A3", "halted, no reset");
    ini.hart_rst_b(1) <= '1';
    wait for 100 ns;
    wait until rising_edge(clk);
    wait for 1 ns;
    dmi_write     (clk, ini, tgt, DM_DMCONTROL, dmcontrol(0, ACKHAVERESET));
    check_dmstatus(clk, ini, tgt, 1, x"004C0CA3", "running, havereset not acknowledged by hart 0");
    dmi_write     (clk, ini, tgt, DM_DMCONTROL, dmcontrol(1, ACKHAVERESET));
    dmi_check     (clk, ini, tgt, DM_DMSTATUS, x"00400CA3", "dmstatus of hart 1 : havereset acknowledged");

    log(ID_LOG_HDR, "resethaltreq of hart 1", C_TB_SCOPE);
    dmi_write(clk, ini, tgt, DM_DMCONTROL, dmcontrol(1, SETRESETHALTREQ));
    for h in 0 to 2 loop
      check_value(tgt.hart_req(h).resethaltreq = '1', h = 1, ERROR, "resethaltreq of hart " & integer'image(h), C_TB_SCOPE);
    end loop;
    dmi_write(clk, ini, tgt, DM_DMCONTROL, dmcontrol(2, CLRRESETHALTREQ));
    check_value(tgt.hart_req(1).resethaltreq, '1', ERROR, "resethaltreq of hart 1 kept by a write for hart 2", C_TB_SCOPE);
    dmi_write(clk, ini, tgt, DM_DMCONTROL, dmcontrol(1, CLRRESETHALTREQ));
    check_value(tgt.hart_req(1).resethaltreq, '0', ERROR, "resethaltreq of hart 1 cleared", C_TB_SCOPE);

    log(ID_LOG_HDR, "Command of hart 2 : continues during the reset of hart 1, ends with the one of hart 2", C_TB_SCOPE);
    dmi_write(clk, ini, tgt, DM_DMCONTROL, dmcontrol(2));
    dmi_write(clk, ini, tgt, DM_COMMAND, CMD_READ or x"00001005");
    for h in 1 to 2 loop
      ini.hart_rst_b(h) <= '0';
      wait for 100 ns;
      wait until rising_edge(clk);
      wait for 1 ns;
      dmi_access (clk, ini, tgt, '0', DM_ABSTRACTCS, x"00000000", v_cs);
      check_value(v_cs(12) = '1', h = 1, ERROR, "abstractcs.busy during the reset of hart " & integer'image(h), C_TB_SCOPE);
      ini.hart_rst_b(h) <= '1';
      wait for 100 ns;
    end loop;
  end procedure;

end package body tb_WardRV_dbg_dm_hart_reset_pkg;
