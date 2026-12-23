-------------------------------------------------------------------------------
-- Title      : WardRV Testbench
-- Project    : 
-------------------------------------------------------------------------------
-- File       : tb_WardRV.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Testbench of WardRV_fsm: firmware in a sparse memory model,
--              end of test by tohost (ACT3) or PASS / FAIL (ACT4)
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-12-17  1.0      mrosiere RV32E, ZICSR, sparse memory (tb_WardRV_mem_pkg), TEST_ENV
--                               ACT3_RV32E (first line of this history)
-- 2026-12-19  1.1      mrosiere WardRV_iss removed: generic MODEL removed,
--                               WardRV_fsm always
-- 2026-12-19  1.2      mrosiere mtip_i written by the program at C_MTIP_ADDR
-- 2026-12-19  1.3      mrosiere Instruction fetch : mem.fetch (a word never
--                               written is a NOP)
-- 2026-12-19  1.4      mrosiere TEST_ENV "BENCH" : console and PASS / FAIL of
--                               ACT4, counters of cycles and instructions
-- 2026-12-20  1.5      mrosiere Generic ZMMUL
-- 2026-12-20  1.6      mrosiere Generic M
-- 2026-12-21  1.7      mrosiere Generic C ; counter of instructions : the
--                               instructions retired (debug_o of the core)
--                               instead of the fetch requests
-- 2026-12-21  1.8      mrosiere Generic RF_READ_PORTS
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;
use     std.textio.all;

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.RV_pkg.all;

library uvvm_util;
context uvvm_util.uvvm_util_context;

use work.WardRV_vips.all;
use work.tb_WardRV_pkg.all;
use work.tb_WardRV_mem_pkg.all;

entity tb_WardRV is
  generic (
    FIRMWARE_FILE  : string  := "firmware.hex";
    SIGNATURE_FILE : string  := "";
    GOLDEN_FILE    : string  := "";
    VERBOSE        : boolean := false;
    RV32E          : boolean := false; -- RV32E core (16 registers)
    ZICSR          : boolean := true;  -- Zicsr
    ZMMUL          : boolean := false; -- Zmmul (multiplications)
    M              : boolean := false; -- M (multiplications and divisions)
    C              : boolean := false; -- C (compressed instructions)
    ALU_WIDTH      : positive := 32;   -- Bits computed by the ALU per cycle
    SHIFT_STEP     : positive := 32;   -- Bits shifted per cycle
    RF_READ_PORTS  : positive := 2;    -- Register file read ports (1 or 2)
    TEST_ENV       : string  := "ACT3" -- Options: "ACT3" (tohost + signature), "ACT3_RV32E" (the same, other address of tohost), "ACT4" (self-checking), "BENCH" (benchmarks : ACT4 console and PASS / FAIL, counters)
  );
end tb_WardRV;

architecture rtl of tb_WardRV is

  -- Test environment
  constant C_IS_ACT4    : boolean := TEST_ENV = "ACT4";
  constant C_IS_BENCH   : boolean := TEST_ENV = "BENCH";
  -- Console and PASS / FAIL (else tohost)
  constant C_CONSOLE    : boolean := C_IS_ACT4 or C_IS_BENCH;
  constant C_TOHOST     : std_logic_vector(31 downto 0) := sel(TEST_ENV = "ACT3_RV32E", C_RV32E_TOHOST_ADDR, C_TOHOST_ADDR);
  constant C_BASE_ADDR  : std_logic_vector(31 downto 0) := sel(C_IS_ACT4, C_ACT4_FIRMWARE_ADDR, C_FIRMWARE_ADDR);
  -- A narrow ALU (ALU_WIDTH < 32) takes more cycles per instruction
  constant C_TIMEOUT    : time    := sel(C_IS_BENCH, C_BENCH_SIM_TIMEOUT, sel(C_IS_ACT4, C_ACT4_SIM_TIMEOUT, C_SIM_TIMEOUT)) * (32 / ALU_WIDTH);

  -- Same word (a store of an 8-bit ALU core : one request per byte)
  function word_eq(a, b : std_logic_vector(31 downto 0)) return boolean is
  begin
    return a(31 downto 2) = b(31 downto 2);
  end function;

  -- The string s contains the string pattern
  function contains(s, pattern : string) return boolean is
  begin
    for i in s'low to s'high - pattern'length + 1 loop
      if s(i to i + pattern'length - 1) = pattern then
        return true;
      end if;
    end loop;
    return false;
  end function;

  -- Signals
  signal clk_i       : std_logic := '0';
  signal arst_b_i    : std_logic := '0';
  signal sim_end     : boolean   := false;

  -- Program and data
  shared variable mem : sparse_mem_t;

  -- ACT3 : signature, at a fixed distance of the section .tohost
  constant C_SIGNATURE     : unsigned(31 downto 0) := unsigned(C_TOHOST) + (unsigned(C_SIGNATURE_ADDR    ) - unsigned(C_TOHOST_ADDR));
  constant C_SIGNATURE_END : unsigned(31 downto 0) := unsigned(C_TOHOST) + (unsigned(C_SIGNATURE_END_ADDR) - unsigned(C_TOHOST_ADDR));

  -- Write the signature in a file, one word per line
  procedure dump_signature(file_name : string) is
    file     f    : text open write_mode is file_name;
    variable l    : line;
    variable addr : unsigned(31 downto 0) := C_SIGNATURE;
  begin
    log(ID_LOG_HDR, "Dump Signature to " & file_name);
    while addr < C_SIGNATURE_END loop
      write    (l, to_hstring(mem.read(std_logic_vector(addr))));
      writeline(f, l);
      addr := addr + 4;
    end loop;
  end procedure;

  -- Core interfaces
  signal imem_ini : imem_ini_t;
  signal imem_tgt : imem_tgt_t;
  signal dmem_ini  : dmem_ini_t;
  signal dmem_tgt  : dmem_tgt_t;

  -- Machine external and timer interrupts (WardRV_fsm), written by the
  -- program at C_MEIP_ADDR and C_MTIP_ADDR
  signal meip      : std_logic := '0';
  signal mtip      : std_logic := '0';

  -- Information of the core : instruction retired (one cycle per instruction)
  signal debug     : wardrv_debug_t;

begin

  -- Clock Generation
  clock_generator(clk_i, C_CLK_PERIOD);

  -- Reset Generation
  p_reset : process
  begin
    vip_reset_pulse(arst_b_i, 5 * C_CLK_PERIOD, "System Reset");
    wait until arst_b_i = '1';
    wait;
  end process;

  dut : entity asylum.WardRV_fsm
    generic map (
      HARTID     => C_HARTID,
      RESET_ADDR => C_BASE_ADDR,
      RV32E      => RV32E,
      ZICSR      => ZICSR,
      ZMMUL      => ZMMUL,
      M          => M,
      C          => C,
      ALU_WIDTH  => ALU_WIDTH,
      SHIFT_STEP    => SHIFT_STEP,
      RF_READ_PORTS => RF_READ_PORTS,
      VERBOSE       => true
    )
    port map (
      clk_i      => clk_i,
      arst_b_i   => arst_b_i,
      imem_ini_o => imem_ini,
      imem_tgt_i => imem_tgt,
      dmem_ini_o => dmem_ini,
      dmem_tgt_i => dmem_tgt,
      meip_i     => meip,
      mtip_i     => mtip,
      debug_o    => debug
    );

  -- Memory Responder
  p_mem : process
    variable v_rdata   : std_logic_vector(31 downto 0);
    variable v_console : line;
    variable v_char    : character;
    variable v_meip    : std_logic := '0';
    variable v_meip_we : boolean   := false;
    variable v_mtip    : std_logic := '0';
    variable v_mtip_we : boolean   := false;
    variable v_words   : natural;
    -- BENCH : counters, the value read is latched by the access to byte 0
    -- (a core with an 8-bit ALU reads a word byte by byte)
    variable v_cycles  : unsigned(31 downto 0) := (others => '0');
    variable v_instret : unsigned(31 downto 0) := (others => '0');
    variable v_counter : std_logic_vector(31 downto 0) := (others => '0');
  begin
    assert TEST_ENV = "ACT3" or TEST_ENV = "ACT3_RV32E" or TEST_ENV = "ACT4" or TEST_ENV = "BENCH"
      report "Unknown TEST_ENV " & TEST_ENV severity failure;

    log(ID_LOG_HDR, "Starting the memory model");

    log(ID_LOG_HDR, "Load data from " & FIRMWARE_FILE);
    v_words := mem.load(FIRMWARE_FILE, C_BASE_ADDR);
    log(ID_LOG_HDR, "Loaded " & integer'image(4*v_words) & " bytes from " & FIRMWARE_FILE);
    
    -- Initialize outputs
    imem_tgt.ready <= '0';
    imem_tgt.inst  <= (others => '0');
    dmem_tgt.ready  <= '0';
    dmem_tgt.rdata  <= (others => '0');

    wait until arst_b_i = '1';

    while not sim_end loop
      wait until rising_edge(clk_i);
      
      -- Default Ready
      imem_tgt.ready <= '0';
      dmem_tgt.ready  <= '0';
      
      v_cycles := v_cycles + 1;
      -- Instructions retired before this cycle
      if debug.instret = '1' then
        v_instret := v_instret + 1;
      end if;

      -- Handle Instruction Fetch
      if imem_ini.valid = '1' then
        -- meip_i / mtip_i written by the previous instruction : pending from
        -- this fetch
        if v_meip_we then
          meip      <= v_meip;
          v_meip_we := false;
        end if;
        if v_mtip_we then
          mtip      <= v_mtip;
          v_mtip_we := false;
        end if;
        v_rdata := mem.fetch(imem_ini.addr);
        imem_tgt.inst  <= v_rdata;
        imem_tgt.ready <= '1';
        print_instruction(imem_ini.addr, v_rdata, VERBOSE);
      end if;
      
      -- Handle Data Access
      -- A core with an 8-bit ALU writes a word byte by byte : the special
      -- words act on their last byte (be(3)), meip_i on its byte 0
      if dmem_ini.valid = '1' then
        if dmem_ini.we = '1' then
          -- Write
          if C_CONSOLE and word_eq(dmem_ini.addr, C_ACT4_HALT_ADDR) then
            -- ACT4 : self-checking test, RVMODEL_HALT_PASS/FAIL (BENCH : the same)
            mem.write(dmem_ini.addr, dmem_ini.wdata, dmem_ini.be);
            if dmem_ini.be(3) = '0' then
              null;
            elsif mem.read(dmem_ini.addr) = C_ACT4_HALT_PASS then
              log(ID_LOG_HDR, "ACT4: TEST PASSED");
            else
              alert(TB_ERROR, "ACT4: TEST FAILED");
            end if;
            sim_end <= dmem_ini.be(3) = '1';
          elsif C_CONSOLE and dmem_ini.addr = C_ACT4_CONSOLE_ADDR then
            -- ACT4 : RVMODEL_IO_WRITE_STR, print each line. BENCH : a line
            -- with "ERROR" fails the test, but the 10 s rule of CoreMark,
            -- which can not hold in simulation
            -- The request is still valid the cycle after the acknowledge : take it once
            v_char := character'val(to_integer(unsigned(dmem_ini.wdata(7 downto 0))));
            if dmem_tgt.ready = '1' then
              null;
            elsif v_char = LF then
              if v_console = null then
                log(ID_SEQUENCER, "DUT: ");
              else
                log(ID_SEQUENCER, "DUT: " & v_console.all);
                if C_IS_BENCH and contains(v_console.all, "ERROR") and not contains(v_console.all, "10 secs") then
                  alert(TB_ERROR, "BENCH: error reported by the program");
                end if;
                deallocate(v_console);
              end if;
            elsif v_char /= CR then
              write(v_console, v_char);
            end if;
          elsif not C_CONSOLE and word_eq(dmem_ini.addr, C_TOHOST) and dmem_ini.be(3) = '0' then
            mem.write(dmem_ini.addr, dmem_ini.wdata, dmem_ini.be);
          elsif not C_CONSOLE and word_eq(dmem_ini.addr, C_TOHOST) then
            mem.write(dmem_ini.addr, dmem_ini.wdata, dmem_ini.be);
            if mem.read(dmem_ini.addr) = C_TOHOST_DATA_OK then
              log(ID_LOG_HDR, "ACT3: TEST PASSED");
            else
              alert(TB_ERROR, "ACT3: TEST FAILED (tohost = 0x" & to_hstring(mem.read(dmem_ini.addr)) & ")");
            end if;
            
            if SIGNATURE_FILE /= "" then
              dump_signature(SIGNATURE_FILE);
              if GOLDEN_FILE /= "" then
                compare_signature(SIGNATURE_FILE, GOLDEN_FILE);
              end if;
            end if;
            sim_end <= true;
          elsif word_eq(dmem_ini.addr, C_MEIP_ADDR) then
            -- meip_i <= wdata(0) at the next instruction fetch, so that the
            -- interrupt is pending during the instruction after the store
            if dmem_ini.be(0) = '1' then
              v_meip    := dmem_ini.wdata(0);
              v_meip_we := true;
            end if;
          elsif word_eq(dmem_ini.addr, C_MTIP_ADDR) then
            -- mtip_i, as meip_i (a timer : mtime >= mtimecmp)
            if dmem_ini.be(0) = '1' then
              v_mtip    := dmem_ini.wdata(0);
              v_mtip_we := true;
            end if;
          else
            mem.write(dmem_ini.addr, dmem_ini.wdata, dmem_ini.be);
            if VERBOSE then
              log(ID_BFM, "Store @ 0x" & to_hstring(dmem_ini.addr) & " : 0x" & to_hstring(dmem_ini.wdata) & " (be:" & to_string(dmem_ini.be) & ")");
            end if;
          end if;
        else
          -- Read
          v_rdata := mem.read(dmem_ini.addr);
          if C_IS_BENCH and (word_eq(dmem_ini.addr, C_CYCLE_ADDR) or word_eq(dmem_ini.addr, C_INSTRET_ADDR)) then
            if dmem_ini.addr(1 downto 0) = "00" then
              v_counter := std_logic_vector(v_cycles) when word_eq(dmem_ini.addr, C_CYCLE_ADDR) else std_logic_vector(v_instret);
            end if;
            v_rdata := v_counter;
          end if;
          if VERBOSE then
            log(ID_BFM, "Load  @ 0x" & to_hstring(dmem_ini.addr) & " : 0x" & to_hstring(v_rdata));
          end if;
          dmem_tgt.rdata <= v_rdata;
        end if;
        dmem_tgt.ready <= '1';
      end if;
    end loop;

    wait;
  end process;

  -- Main Sequencer
  process
  begin
    -- UVVM Setup
    report_global_ctrl(VOID);
    enable_log_msg(ALL_MESSAGES);
    
    log(ID_LOG_HDR, "Starting Simulation of WardRV");

    -- Wait for reset deassertion
    wait until arst_b_i = '1';

    wait until sim_end for C_TIMEOUT;

    if not sim_end 
    then
      alert(TB_ERROR, "Simulation Timeout");
    end if;

    report_alert_counters(FINAL);
    std.env.stop;

  end process;


end rtl;