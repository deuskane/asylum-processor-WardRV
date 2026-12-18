-------------------------------------------------------------------------------
-- Title      : tb_WardRV_dbg_dm_rv32e_pkg
-- Project    : WardRV
-------------------------------------------------------------------------------
-- File       : tb_WardRV_dbg_dm_rv32e_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario rv32e of tb_WardRV_dbg_dm : Debug Module of an RV32E core
--              (RV32E) : x16 to x31 do not exist
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-12-17  1.0      mrosiere Created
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

package tb_WardRV_dbg_dm_rv32e_pkg is

  -- Debug Module of an RV32E core
  -- (RV32E) : x16 to x31 do not exist
  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t);

end package tb_WardRV_dbg_dm_rv32e_pkg;

package body tb_WardRV_dbg_dm_rv32e_pkg is

  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t) is
  begin
    activate_and_halt(clk, ini, tgt);

    log(ID_LOG_HDR, "x16 and x31 do not exist", C_TB_SCOPE);
    dmi_write   (clk, ini, tgt, DM_COMMAND, CMD_READ  or x"00001010");
    check_cmderr(clk, ini, tgt, CMDERR_EXCEPTION, "read x16");
    dmi_write   (clk, ini, tgt, DM_COMMAND, CMD_WRITE or x"0000101F");
    check_cmderr(clk, ini, tgt, CMDERR_EXCEPTION, "write x31");
    hart_check  (clk, ini, tgt, DBG_GO, x"00000000", "No command started");

    log(ID_LOG_HDR, "x15 exists", C_TB_SCOPE);
    dmi_write   (clk, ini, tgt, DM_DATA0  , x"12345678");
    dmi_write   (clk, ini, tgt, DM_COMMAND, CMD_WRITE or x"0000100F");
    check_program(clk, ini, tgt, (x"B0002783", NOP, NOP, NOP, EBREAK), "write x15"); -- lw x15, data0(zero)
    end_command (clk, ini, tgt, CMDERR_NONE, "write x15");
  end procedure;

end package body tb_WardRV_dbg_dm_rv32e_pkg;
