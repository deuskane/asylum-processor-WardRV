-------------------------------------------------------------------------------
-- Title      : tb_WardRV_dbg_dm_byte_pkg
-- Project    : WardRV
-------------------------------------------------------------------------------
-- File       : tb_WardRV_dbg_dm_byte_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Scenario byte of tb_WardRV_dbg_dm : byte writes of the hart
--              in the debug memory (a core with a narrow ALU writes a word
--              byte by byte)
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-12-18  1.0      mrosiere Created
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

package tb_WardRV_dbg_dm_byte_pkg is

  -- HALTED / RESUMING strobes on byte 0 only, data registers written byte by byte
  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t);

end package tb_WardRV_dbg_dm_byte_pkg;

package body tb_WardRV_dbg_dm_byte_pkg is

  procedure run(signal clk : in std_logic; signal ini : out dm_ini_t; signal tgt : in dm_tgt_t) is
  begin
    dmi_write(clk, ini, tgt, DM_DMCONTROL, x"00000001");          -- dmactive
    dmi_write(clk, ini, tgt, DM_DMCONTROL, x"10000001");          -- ackhavereset

    log(ID_LOG_HDR, "HALTED : strobe on byte 0 only", C_TB_SCOPE);
    hart_write(clk, ini, tgt, DBG_HALTED  , x"00000000", "1110");
    dmi_check (clk, ini, tgt, DM_DMSTATUS , x"00400CA3", "bytes 1 to 3 : still running");
    hart_write(clk, ini, tgt, DBG_HALTED  , x"00000000", "0001");
    dmi_check (clk, ini, tgt, DM_DMSTATUS , x"004003A3", "byte 0 : allhalted");

    log(ID_LOG_HDR, "Data registers : the bytes not enabled keep their value", C_TB_SCOPE);
    dmi_write (clk, ini, tgt, DM_DATA0    , x"11223344");
    dmi_write (clk, ini, tgt, DM_DATA1    , x"55667788");
    hart_write(clk, ini, tgt, DBG_DATA    , x"FFFFFFAA", "0001");
    dmi_check (clk, ini, tgt, DM_DATA0    , x"112233AA", "byte 0 of data0");
    hart_write(clk, ini, tgt, DBG_DATA    , x"BBCCFFFF", "1100");
    dmi_check (clk, ini, tgt, DM_DATA0    , x"BBCC33AA", "half-word 1 of data0");
    hart_write(clk, ini, tgt, DBG_DATA    , x"FFFFDDFF", "0010");
    dmi_check (clk, ini, tgt, DM_DATA0    , x"BBCCDDAA", "byte 1 of data0");
    hart_write(clk, ini, tgt, DBG_DATA + 4, x"EEFFFFFF", "1000");
    dmi_check (clk, ini, tgt, DM_DATA1    , x"EE667788", "byte 3 of data1");
    dmi_check (clk, ini, tgt, DM_DATA0    , x"BBCCDDAA", "data0 unchanged");
    hart_check(clk, ini, tgt, DBG_DATA    , x"BBCCDDAA", "data0 read by the hart");

    log(ID_LOG_HDR, "RESUMING : strobe on byte 0 only", C_TB_SCOPE);
    dmi_write (clk, ini, tgt, DM_DMCONTROL, x"40000001");          -- resumereq
    hart_write(clk, ini, tgt, DBG_RESUMING, x"00000000", "0010");
    dmi_check (clk, ini, tgt, DM_DMSTATUS , x"004003A3", "byte 1 : still halted");
    hart_write(clk, ini, tgt, DBG_RESUMING, x"00000000", "0001");
    dmi_check (clk, ini, tgt, DM_DMSTATUS , x"00430CA3", "byte 0 : running, allresumeack");
  end procedure;

end package body tb_WardRV_dbg_dm_byte_pkg;
