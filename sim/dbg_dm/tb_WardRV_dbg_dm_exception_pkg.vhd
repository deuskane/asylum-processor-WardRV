-------------------------------------------------------------------------------
-- Title      : tb_WardRV_dbg_dm_exception_pkg
-- Project    : WardRV
-------------------------------------------------------------------------------
-- File       : tb_WardRV_dbg_dm_exception_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario exception of tb_WardRV_dbg_dm : the hart writes
--              EXCEPTION (exception entry of the debug ROM) during a command :
--              end of the command, cmderr 3, still halted ; the next command
--              runs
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

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.WardRV_debug_pkg.all;

use     work.tb_WardRV_dbg_dm_bfm_pkg.all;

package tb_WardRV_dbg_dm_exception_pkg is

  -- exception of the hart during a command : cmderr 3
  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t);

end package tb_WardRV_dbg_dm_exception_pkg;

package body tb_WardRV_dbg_dm_exception_pkg is

  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t) is
    variable v_data : std_logic_vector(32-1 downto 0);
  begin
    activate_and_halt(clk, ini, tgt);

    log(ID_LOG_HDR, "Exception of the hart during a command", C_TB_SCOPE);
    dmi_write   (clk, ini, tgt, DM_COMMAND, CMD_READ or x"00000800");      -- CSR 0x800 (the hart decides)
    hart_check  (clk, ini, tgt, DBG_GO, x"00000001", "command started");
    hart_write  (clk, ini, tgt, DBG_EXCEPTION);                            -- exception entry of the ROM
    hart_check  (clk, ini, tgt, DBG_GO, x"00000000", "GO cleared by EXCEPTION");
    dmi_access  (clk, ini, tgt, '0', DM_ABSTRACTCS, x"00000000", v_data);
    check_value (v_data(12), '0', ERROR, "abstractcs.busy after EXCEPTION", C_TB_SCOPE);
    dmi_access  (clk, ini, tgt, '0', DM_DMSTATUS, x"00000000", v_data);
    check_value (v_data(9), '1', ERROR, "dmstatus.allhalted after EXCEPTION", C_TB_SCOPE);
    check_cmderr(clk, ini, tgt, CMDERR_EXCEPTION, "exception of the hart");
    check_cmderr(clk, ini, tgt, CMDERR_NONE     , "cleared");

    log(ID_LOG_HDR, "The next command runs", C_TB_SCOPE);
    dmi_write   (clk, ini, tgt, DM_COMMAND, CMD_READ or x"00001005");
    hart_check  (clk, ini, tgt, DBG_GO, x"00000001", "next command started");
    end_command (clk, ini, tgt, CMDERR_NONE, "next command");
  end procedure;

end package body tb_WardRV_dbg_dm_exception_pkg;
