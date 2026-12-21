-------------------------------------------------------------------------------
-- Title      : WardRV Testbench Package
-- Project    : 
-------------------------------------------------------------------------------
-- File       : tb_WardRV_pkg.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: Shared code for WardRV testbenches
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;
use     std.textio.all;

library uvvm_util;
context uvvm_util.uvvm_util_context;

package tb_WardRV_pkg is

  -- Constants
  constant C_CLK_PERIOD         : time := 10 ns;
  constant C_SIM_TIMEOUT        : time := 500 us;
  constant C_FIRMWARE_ADDR      : std_logic_vector(31 downto 0) := x"80000000";
  constant C_TOHOST_ADDR        : std_logic_vector(31 downto 0) := x"80200000";
  constant C_RV32E_TOHOST_ADDR  : std_logic_vector(31 downto 0) := x"81000000"; -- ACT3 suite RV32E (link_rv32e.ld) : after the 15 MB of jal-01
  constant C_FROMHOST_ADDR      : std_logic_vector(31 downto 0) := x"80200100";
  constant C_SIGNATURE_ADDR     : std_logic_vector(31 downto 0) := x"80202104";
  constant C_SIGNATURE_END_ADDR : std_logic_vector(31 downto 0) := x"80203000";
  constant C_MEM_SIZE           : integer := to_integer(unsigned(C_SIGNATURE_END_ADDR) - unsigned(C_FIRMWARE_ADDR));
  constant C_TOHOST_DATA_OK     : std_logic_vector(31 downto 0) := x"00000001";
  constant C_HARTID             : std_logic_vector(31 downto 0) := x"900DC0DE";
  constant C_MEIP_ADDR          : std_logic_vector(31 downto 0) := x"80300000"; -- meip_i <= wdata(0) at the next instruction fetch
  constant C_MTIP_ADDR          : std_logic_vector(31 downto 0) := x"80300004"; -- mtip_i <= wdata(0) at the next instruction fetch

  -- BENCH environment (esw/bench) : program at C_FIRMWARE_ADDR, console and
  -- PASS / FAIL of ACT4, and two counters read by the program
  constant C_CYCLE_ADDR         : std_logic_vector(31 downto 0) := x"80300008"; -- Clock cycles since the reset
  constant C_INSTRET_ADDR       : std_logic_vector(31 downto 0) := x"8030000C"; -- Instructions retired since the reset (debug_o of the core)
  constant C_BENCH_SIM_TIMEOUT  : time := 200 ms;

  -- ACT4 environment (see esw/compliance_act4/config/wardrv : link.ld and rvmodel_macros.h)
  -- Self-checking tests : no signature, the test writes its status at C_ACT4_HALT_ADDR
  constant C_ACT4_FIRMWARE_ADDR : std_logic_vector(31 downto 0) := x"00004000"; -- TEST_BASE
  constant C_ACT4_MEM_SIZE      : integer := 16#80000#;                         -- Code, data and stack
  constant C_ACT4_HALT_ADDR     : std_logic_vector(31 downto 0) := x"20000000"; -- RVMODEL_HALT_PASS/FAIL
  constant C_ACT4_HALT_PASS     : std_logic_vector(31 downto 0) := x"075BCD15"; -- 123456789
  constant C_ACT4_CONSOLE_ADDR  : std_logic_vector(31 downto 0) := x"10000000"; -- RVMODEL_IO_WRITE_STR
  constant C_ACT4_SIM_TIMEOUT   : time := 10 ms;

  -- Memory Type
  type ram_t is array (natural range <>) of character;

  -- Select a value depending of a condition
  function sel(cond : boolean; a, b : std_logic_vector) return std_logic_vector;
  function sel(cond : boolean; a, b : integer         ) return integer;
  function sel(cond : boolean; a, b : time            ) return time;

  -- Helper to read Hex
  procedure init_ram(
    constant file_name : in string;
    signal   ram       : out ram_t
  );

  -- Helper to dump memory signature
  procedure dump_signature (
    constant file_name : in string;
    constant start_addr : in std_logic_vector(31 downto 0);
    constant size       : in integer;
    signal   mem        : in ram_t
  );

  -- Helper to print instruction
  procedure print_instruction(
    constant addr    : in std_logic_vector;
    constant inst    : in std_logic_vector;
    constant verbose : in boolean
  );

  -- Helper to compare signature with golden file
  procedure compare_signature (
    constant sig_file    : in string;
    constant golden_file : in string
  );

  -- Helper to write to memory
  procedure write_mem(
    signal   mem     : inout ram_t;
    constant addr    : in std_logic_vector(31 downto 0);
    constant wdata   : in std_logic_vector(31 downto 0);
    constant be      : in std_logic_vector(3 downto 0);
    constant verbose : in boolean;
    constant base    : in std_logic_vector(31 downto 0) := C_FIRMWARE_ADDR
  );

  -- Helper to read from memory
  procedure read_mem(
    signal   mem     : in ram_t;
    constant addr    : in std_logic_vector(31 downto 0);
    variable rdata   : out std_logic_vector(31 downto 0);
    constant verbose : in boolean;
    constant base    : in std_logic_vector(31 downto 0) := C_FIRMWARE_ADDR
  );

end package tb_WardRV_pkg;

package body tb_WardRV_pkg is

  function sel(cond : boolean; a, b : std_logic_vector) return std_logic_vector is
  begin
    if cond then return a; else return b; end if;
  end function;

  function sel(cond : boolean; a, b : integer) return integer is
  begin
    if cond then return a; else return b; end if;
  end function;

  function sel(cond : boolean; a, b : time) return time is
  begin
    if cond then return a; else return b; end if;
  end function;

  procedure init_ram(
    constant file_name : in string;
    signal   ram       : out ram_t
  ) is
    file f_in       : text open read_mode is file_name;
    variable l      : line;
    variable word   : std_logic_vector(31 downto 0);
    variable addr   : integer := 0;
    variable good   : boolean;
  begin
    log(ID_LOG_HDR, "Load data from " & file_name);

    while not endfile(f_in) and addr < ram'length loop
      readline(f_in, l);
      if l'length > 0 then
        hread(l, word, good);
        --report "Read 0x" & to_hstring(word) & " from " & file_name & " at line " & integer'image(addr/4 + 1);
        if good then
          -- Little Endian loading using character conversion
          ram(addr)   <= character'val(to_integer(unsigned(word(7  downto  0))));
          ram(addr+1) <= character'val(to_integer(unsigned(word(15 downto  8))));
          ram(addr+2) <= character'val(to_integer(unsigned(word(23 downto 16))));
          ram(addr+3) <= character'val(to_integer(unsigned(word(31 downto 24))));
          addr := addr + 4;
        end if;
      end if;
    end loop;
        
    --if addr < C_MEM_SIZE then
    --  ram(addr to C_MEM_SIZE - 1) <= (others => x"00");
    --end if;
    
    log(ID_LOG_HDR, "Loaded " & integer'image(addr) & " bytes from " & file_name);

  end procedure;

  procedure print_instruction(
    constant addr    : in std_logic_vector;
    constant inst    : in std_logic_vector;
    constant verbose : in boolean
  ) is
  begin
    if verbose then
      log(ID_BFM, "Fetch @ 0x" & to_hstring(addr) & " : 0x" & to_hstring(inst));
    end if;
  end procedure;

  -- Dump signature at the end of simulation
  procedure dump_signature (
    constant file_name : in string;
    constant start_addr : in std_logic_vector(31 downto 0);
    constant size       : in integer;
    signal   mem        : in ram_t
  ) is
    file f_sig          : text;
    variable l          : line;
    variable v_sig_addr : integer;
    variable v_wdata    : std_logic_vector(31 downto 0);
  begin
    log(ID_LOG_HDR, "Dump Signature to " & file_name);

    file_open(f_sig, file_name, write_mode);
    v_sig_addr := to_integer(unsigned(start_addr));
    for i in 0 to (size/4)-1 loop
      exit when v_sig_addr > mem'length - 4;
      v_wdata(31 downto 24) := std_logic_vector(to_unsigned(character'pos(mem(v_sig_addr+3)), 8));
      v_wdata(23 downto 16) := std_logic_vector(to_unsigned(character'pos(mem(v_sig_addr+2)), 8));
      v_wdata(15 downto  8) := std_logic_vector(to_unsigned(character'pos(mem(v_sig_addr+1)), 8));
      v_wdata(7  downto  0) := std_logic_vector(to_unsigned(character'pos(mem(v_sig_addr)),   8));
      write(l, to_hstring(v_wdata));
      writeline(f_sig, l);
      v_sig_addr := v_sig_addr + 4;
    end loop;
    file_close(f_sig);
  end procedure;

  -- Compare signature against golden reference
  procedure compare_signature (
    constant sig_file    : in string;
    constant golden_file : in string
  ) is
    file f_sig          : text;
    file f_gold         : text;
    variable l_sig      : line;
    variable l_gold     : line;
    variable v_sig      : std_logic_vector(31 downto 0);
    variable v_gold     : std_logic_vector(31 downto 0);
    variable v_good_sig : boolean;
    variable v_good_gold: boolean;
    variable v_line_cnt : integer := 0;
    variable v_errors   : integer := 0;
  begin
    log(ID_LOG_HDR, "Comparing " & sig_file & " with " & golden_file);
    file_open(f_sig,  sig_file,    read_mode);
    file_open(f_gold, golden_file, read_mode);

    while not endfile(f_gold) loop
      v_line_cnt := v_line_cnt + 1;
      readline(f_sig,  l_sig);
      readline(f_gold, l_gold);
      hread(l_sig,  v_sig,  v_good_sig);
      hread(l_gold, v_gold, v_good_gold);

      if v_sig /= v_gold then
        v_errors := v_errors + 1;
        alert(TB_ERROR, "Signature mismatch at line " & integer'image(v_line_cnt) & 
              ": Expected 0x" & to_hstring(v_gold) & ", Got 0x" & to_hstring(v_sig));
      end if;
    end loop;

    if v_errors = 0 then
      log(ID_LOG_HDR, "Signature comparison SUCCESSFUL (" & integer'image(v_line_cnt) & " lines checked)");
    end if;

    file_close(f_sig);
    file_close(f_gold);
  end procedure;

  procedure write_mem(
    signal   mem     : inout ram_t;
    constant addr    : in std_logic_vector(31 downto 0);
    constant wdata   : in std_logic_vector(31 downto 0);
    constant be      : in std_logic_vector(3 downto 0);
    constant verbose : in boolean;
    constant base    : in std_logic_vector(31 downto 0) := C_FIRMWARE_ADDR
  ) is
    variable v_addr      : integer;
    variable v_maddr_tmp : std_logic_vector(31 downto 0);
  begin
    --report "Write Request: Addr=0x" & to_hstring(addr) & " Data=0x" & to_hstring(wdata) & " BE=" & to_string(be);
    v_maddr_tmp := addr(31 downto 2) & "00";
    v_addr      := to_integer(signed(unsigned(v_maddr_tmp) - unsigned(base)));

    if v_addr >= 0 and v_addr < mem'length - 3 then
      if verbose then
        log(ID_BFM, "Store @ 0x" & to_hstring(addr) & " : 0x" & to_hstring(wdata) & " (be:" & to_string(be) & ")");
      end if;
      if be(0) = '1' then mem(v_addr)   <= character'val(to_integer(unsigned(wdata(7 downto 0)))); end if;
      if be(1) = '1' then mem(v_addr+1) <= character'val(to_integer(unsigned(wdata(15 downto 8)))); end if;
      if be(2) = '1' then mem(v_addr+2) <= character'val(to_integer(unsigned(wdata(23 downto 16)))); end if;
      if be(3) = '1' then mem(v_addr+3) <= character'val(to_integer(unsigned(wdata(31 downto 24)))); end if;
    else
      if verbose then
        log(ID_BFM, "Access Out of Bounds @ 0x" & to_hstring(addr));
      end if;
    end if;
  end procedure;

  procedure read_mem(
    signal   mem     : in ram_t;
    constant addr    : in std_logic_vector(31 downto 0);
    variable rdata   : out std_logic_vector(31 downto 0);
    constant verbose : in boolean;
    constant base    : in std_logic_vector(31 downto 0) := C_FIRMWARE_ADDR
  ) is
    variable v_addr      : integer;
    variable v_maddr_tmp : std_logic_vector(31 downto 0);
  begin
    v_maddr_tmp := addr(31 downto 2) & "00";
    v_addr      := to_integer(signed(unsigned(v_maddr_tmp) - unsigned(base)));

    if v_addr >= 0 and v_addr < mem'length - 3 then
      rdata(7 downto 0)   := std_logic_vector(to_unsigned(character'pos(mem(v_addr)), 8));
      rdata(15 downto 8)  := std_logic_vector(to_unsigned(character'pos(mem(v_addr+1)), 8));
      rdata(23 downto 16) := std_logic_vector(to_unsigned(character'pos(mem(v_addr+2)), 8));
      rdata(31 downto 24) := std_logic_vector(to_unsigned(character'pos(mem(v_addr+3)), 8));
      if verbose then
        log(ID_BFM, "Load  @ 0x" & to_hstring(addr) & " : 0x" & to_hstring(rdata));
      end if;
    else
      rdata := (others => '0');
      if verbose then
        log(ID_BFM, "Access Out of Bounds @ 0x" & to_hstring(addr));
      end if;
    end if;
  end procedure;

end package body tb_WardRV_pkg;
