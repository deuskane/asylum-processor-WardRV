-------------------------------------------------------------------------------
-- Title      : WardRV Debug - OpenOCD + GDB co-simulation testbench
-- Project    :
-------------------------------------------------------------------------------
-- File       : tb_WardRV_openocd.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: WardRV_fsm (DEBUG_ENABLE, RESETHALTREQ_ENABLE, NB_TRIGGERS) +
--              WardRV_debug (PROGBUF_SIZE, DATA_COUNT, SBA_ENABLE) driven
--              by a real debugger : OpenOCD (remote_bitbang adapter) drives
--              the JTAG pins through rbb_jtag of the co-simulation kit
--              asylum:verification:openocd (rbb_server.c in PIN mode,
--              called at each clk cycle through VHPIDIRECT, TCK = clk / 2),
--              and GDB runs sim/openocd/scenario.py (hooks rbb/cosim.sh of
--              the kit).
--              - The debug options are written in cosim.cfg for the
--                scenario, which checks them against OpenOCD.
--              - RAM of 64 KB at C_FIRMWARE_ADDR loaded with FIRMWARE_FILE,
--                shared by the core and the System Bus Access, answer in one
--                cycle. ndmreset resets the core, not the debug unit.
--              - NB_HART > 1 : the cores share the RAM and the debug unit
--                (sim/openocd/scenario_2h.py).
--              - End when OpenOCD quits, error after C_TIMEOUT.
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-11-17  1.0      mrosiere Created
-- 2026-11-24  1.1      mrosiere JTAG pins driven by rbb_jtag of the co-simulation
-- 2026-12-21  1.2      mrosiere Generic C (cosim.cfg : C)
--                               kit asylum:verification:openocd
-- 2027-01-01  1.3      mrosiere Generic NB_HART
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;
use     std.textio.all;

library uvvm_util;
context uvvm_util.uvvm_util_context;

library asylum;
use     asylum.jtag_pkg.all;
use     asylum.WardRV_pkg.all;
use     asylum.WardRV_debug_pkg.all;

library asylum_uvvm;

use     work.tb_WardRV_pkg.all;

entity tb_WardRV_openocd is
  generic (
    NB_HART                 : positive := 1                      -- mhartid C_HARTID + h, one RAM for all
   ;RV32E                   : boolean  := false
   ;C                       : boolean  := false
   ;ALU_WIDTH               : positive := 32
   ;PROGBUF_SIZE            : natural  := 2
   ;DATA_COUNT              : positive := 2
   ;SBA_ENABLE              : boolean  := true
   ;AARPOSTINCREMENT_ENABLE : boolean  := false
   ;TRIGGER_RANGE_ENABLE    : boolean  := false
   ;NB_TRIGGERS             : natural  := 2
   ;FIRMWARE_FILE           : string   := "openocd/fw/fw.hex"
   ;VERBOSE                 : boolean  := false
  );
end entity tb_WardRV_openocd;

architecture sim of tb_WardRV_openocd is

  constant C_SCOPE     : string  := "tb_WardRV_openocd";
  constant C_IDCODE    : std_logic_vector(32-1 downto 0) := x"1DEB0001";  -- sim/openocd/wardrv.cfg
  constant C_RAM_SIZE  : natural := 16#10000#;                             -- esw/openocd/link.ld
  constant C_TIMEOUT   : time    := 500 ms;

  signal   clk_i       : std_logic;
  signal   clk_ena     : boolean := true;
  signal   arst_b_i    : std_logic;
  signal   hart_rst_b  : std_logic;
  signal   ndmreset    : std_logic;
  signal   quit        : boolean := false;
  signal   rbb_quit    : std_logic;
  signal   rbb_tdo     : std_logic;

  type     imem_inis_t is array (natural range <>) of imem_ini_t;
  type     imem_tgts_t is array (natural range <>) of imem_tgt_t;

  signal   mem         : ram_t(0 to C_RAM_SIZE-1);
  signal   imem_ini    : imem_inis_t(NB_HART-1 downto 0);
  signal   imem_tgt    : imem_tgts_t(NB_HART-1 downto 0);
  signal   dmem_ini    : dmem_inis_t(NB_HART-1 downto 0);
  signal   dmem_tgt    : dmem_tgts_t(NB_HART-1 downto 0);
  signal   sba_ini     : dmem_ini_t;
  signal   sba_tgt     : dmem_tgt_t;

  signal   jtag_ini    : jtag_ini_t := (tck => '0', trst_n => '1', tms => '1', tdi => '0');
  signal   jtag_tgt    : jtag_tgt_t;
  signal   dbg_hart_req: dbg_hart_reqs_t(NB_HART-1 downto 0);
  signal   dbg_mem_ini : dmem_inis_t(NB_HART-1 downto 0);
  signal   dbg_mem_tgt : dmem_tgts_t(NB_HART-1 downto 0);

begin  -- architecture sim

  clock_generator(clk_i, clk_ena, C_CLK_PERIOD, "TB Clock");
  arst_b_i   <= '0', '1' after 100 ns;
  hart_rst_b <= arst_b_i and not ndmreset;

  -----------------------------------------------------------------------------
  -- DUT
  -----------------------------------------------------------------------------
  gen_core : for h in 0 to NB_HART-1
  generate
    ins_core : entity asylum.WardRV_fsm
      generic map
      (HARTID              => std_logic_vector(unsigned(C_HARTID) + h)
      ,RESET_ADDR          => C_FIRMWARE_ADDR
      ,RV32E               => RV32E
      ,C                   => C
      ,ALU_WIDTH           => ALU_WIDTH
      ,VERBOSE             => VERBOSE
      ,DEBUG_ENABLE        => true
      ,NB_TRIGGERS         => NB_TRIGGERS
      ,RESETHALTREQ_ENABLE => true
      ,TRIGGER_RANGE_ENABLE => TRIGGER_RANGE_ENABLE
      )
      port map
      (clk_i               => clk_i
      ,arst_b_i            => hart_rst_b
      ,imem_ini_o          => imem_ini(h)
      ,imem_tgt_i          => imem_tgt(h)
      ,dmem_ini_o          => dmem_ini(h)
      ,dmem_tgt_i          => dmem_tgt(h)
      ,meip_i              => '0'
      ,dbg_hart_req_i      => dbg_hart_req(h)
      ,dbg_mem_ini_o       => dbg_mem_ini(h)
      ,dbg_mem_tgt_i       => dbg_mem_tgt(h)
      );
  end generate gen_core;

  ins_debug : entity asylum.WardRV_debug
    generic map
    (NB_HART                 => NB_HART
    ,IDCODE_VALUE            => C_IDCODE
    ,RV32E                   => RV32E
    ,PROGBUF_SIZE            => PROGBUF_SIZE
    ,DATA_COUNT              => DATA_COUNT
    ,SBA_ENABLE              => SBA_ENABLE
    ,RESETHALTREQ_ENABLE     => true
    ,AARPOSTINCREMENT_ENABLE => AARPOSTINCREMENT_ENABLE
    )
    port map
    (jtag_ini_i              => jtag_ini
    ,jtag_tgt_o              => jtag_tgt
    ,clk_i                   => clk_i
    ,arst_b_i                => arst_b_i
    ,hart_rst_b_i            => (NB_HART-1 downto 0 => hart_rst_b)
    ,dbg_hart_req_o          => dbg_hart_req
    ,dbg_mem_ini_i           => dbg_mem_ini
    ,dbg_mem_tgt_o           => dbg_mem_tgt
    ,ndmreset_o              => ndmreset
    ,sba_dmem_ini_o          => sba_ini
    ,sba_dmem_tgt_i          => sba_tgt
    );

  -----------------------------------------------------------------------------
  -- RAM : cores (imem, dmem) and System Bus Access, answer in one cycle
  -----------------------------------------------------------------------------
  p_mem : process
    variable v_rdata : std_logic_vector(32-1 downto 0);
  begin
    init_ram(FIRMWARE_FILE, mem);
    loop
      wait until rising_edge(clk_i);
      sba_tgt  <= DMEM_TGT_NULL;
      for h in 0 to NB_HART-1 loop
        imem_tgt(h) <= (ready => '0', inst  => (others => '0'));
        dmem_tgt(h) <= DMEM_TGT_NULL;
        if imem_ini(h).valid = '1'
        then
          read_mem(mem, imem_ini(h).addr, v_rdata, VERBOSE);
          imem_tgt(h) <= (ready => '1', inst => v_rdata);
        end if;
        if dmem_ini(h).valid = '1' and dmem_ini(h).we = '1'
        then
          write_mem(mem, dmem_ini(h).addr, dmem_ini(h).wdata, dmem_ini(h).be, VERBOSE);
          dmem_tgt(h).ready <= '1';
        elsif dmem_ini(h).valid = '1'
        then
          read_mem(mem, dmem_ini(h).addr, v_rdata, VERBOSE);
          dmem_tgt(h) <= (ready => '1', rdata => v_rdata, err => '0');
        end if;
      end loop;
      if sba_ini.valid = '1' and sba_tgt.ready = '0' and sba_ini.we = '1'
      then
        write_mem(mem, sba_ini.addr, sba_ini.wdata, sba_ini.be, VERBOSE);
        sba_tgt.ready <= '1';
      elsif sba_ini.valid = '1' and sba_tgt.ready = '0'
      then
        read_mem(mem, sba_ini.addr, v_rdata, VERBOSE);
        sba_tgt <= (ready => '1', rdata => v_rdata, err => '0');
      end if;
    end loop;
  end process;

  -----------------------------------------------------------------------------
  -- JTAG : OpenOCD remote_bitbang (PIN mode of the kit), one call per clk cycle
  -----------------------------------------------------------------------------
  ins_rbb : entity asylum_uvvm.rbb_jtag
    generic map
    (CLK_DIV         => 1
    )
    port map
    (clk_i           => clk_i
    ,arst_b_i        => arst_b_i
    ,tck_o           => jtag_ini.tck
    ,tms_o           => jtag_ini.tms
    ,tdi_o           => jtag_ini.tdi
    ,trst_b_o        => open                               -- reset_config none
    ,srst_b_o        => open
    ,tdo_i           => rbb_tdo
    ,quit_o          => rbb_quit
    );

  -- TDO is driven in Shift-IR / Shift-DR only (pull-up otherwise)
  rbb_tdo <= jtag_tgt.tdo when jtag_tgt.tdo_en = '1' else '1';
  quit    <= rbb_quit = '1';

  -----------------------------------------------------------------------------
  -- Debug options for the scenario, end of the simulation
  -----------------------------------------------------------------------------
  p_main : process
    file     f_cfg  : text;
    variable v_line : line;
  begin
    report_global_ctrl(VOID);
    enable_log_msg(ALL_MESSAGES);

    file_open(f_cfg, "cosim.cfg", write_mode);
    write(v_line, "RV32E="        & integer'image(boolean'pos(RV32E)));         writeline(f_cfg, v_line);
    write(v_line, "C="            & integer'image(boolean'pos(C)));             writeline(f_cfg, v_line);
    write(v_line, "PROGBUF_SIZE=" & integer'image(PROGBUF_SIZE));               writeline(f_cfg, v_line);
    write(v_line, "DATA_COUNT="   & integer'image(DATA_COUNT));                 writeline(f_cfg, v_line);
    write(v_line, "SBA_ENABLE="   & integer'image(boolean'pos(SBA_ENABLE)));    writeline(f_cfg, v_line);
    write(v_line, "NB_TRIGGERS="  & integer'image(NB_TRIGGERS));                writeline(f_cfg, v_line);
    file_close(f_cfg);
    log(ID_LOG_HDR, "Co-simulation : NB_HART " & integer'image(NB_HART) & ", RV32E " & boolean'image(RV32E) & ", C " & boolean'image(C) & ", PROGBUF_SIZE " & integer'image(PROGBUF_SIZE) &
        ", DATA_COUNT " & integer'image(DATA_COUNT) & ", SBA_ENABLE " & boolean'image(SBA_ENABLE) &
        ", NB_TRIGGERS " & integer'image(NB_TRIGGERS) & ", AARPOSTINCREMENT_ENABLE " & boolean'image(AARPOSTINCREMENT_ENABLE) &
        ", TRIGGER_RANGE_ENABLE " & boolean'image(TRIGGER_RANGE_ENABLE), C_SCOPE);

    wait until quit for C_TIMEOUT;
    if quit
    then
      log(ID_LOG_HDR, "OpenOCD quit at " & integer'image(now / 1 us) & " us", C_SCOPE);
    else
      alert(TB_ERROR, "Timeout : OpenOCD still connected", C_SCOPE);
    end if;
    report_alert_counters(FINAL);
    std.env.stop;
    wait;
  end process;

end architecture sim;
