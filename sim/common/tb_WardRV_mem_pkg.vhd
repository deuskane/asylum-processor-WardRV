-------------------------------------------------------------------------------
-- Title      : tb_WardRV_mem_pkg
-- Project    : WardRV
-------------------------------------------------------------------------------
-- File       : tb_WardRV_mem_pkg.vhd
-- Author     : mrosiere
-------------------------------------------------------------------------------
-- Description: Sparse memory of tb_WardRV : the whole 32-bit address space, a
--              page is allocated by its first write. A word never written
--              reads 0.
--              Program file : one 32-bit word per line (hexadecimal), at
--              consecutive addresses from the base address ; a line
--              @<byte address> moves to this address. A program of 15 MB with
--              a few KB of useful code (ACT3 rv32e jal-01 : jumps of 1 MB)
--              stays small in the repository and in the simulation.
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
use     std.textio.all;

package tb_WardRV_mem_pkg is

  subtype word_t is std_logic_vector(31 downto 0);

  type sparse_mem_t is protected
    -- Load a program file, return the number of words
    impure function load(file_name : string; base : word_t) return natural;

    -- Word that contains the byte address addr
    impure function read(addr : word_t) return word_t;

    -- Write the bytes of be in the word that contains the byte address addr
    procedure write(addr : word_t; wdata : word_t; be : std_logic_vector(3 downto 0));
  end protected sparse_mem_t;

end package tb_WardRV_mem_pkg;

package body tb_WardRV_mem_pkg is

  type sparse_mem_t is protected body

    -- 2**20 pages of 1024 words
    type page_t     is array (0 to 2**10-1) of word_t;
    type page_ptr_t is access page_t;
    type pages_t    is array (0 to 2**20-1) of page_ptr_t;

    variable pages : pages_t;

    impure function read(addr : word_t) return word_t is
      constant PAGE : natural := to_integer(unsigned(addr(31 downto 12)));
      constant WORD : natural := to_integer(unsigned(addr(11 downto  2)));
    begin
      if pages(PAGE) = null
      then
        return x"00000000";
      end if;
      return pages(PAGE)(WORD);
    end function read;

    procedure write(addr : word_t; wdata : word_t; be : std_logic_vector(3 downto 0)) is
      constant PAGE : natural := to_integer(unsigned(addr(31 downto 12)));
      constant WORD : natural := to_integer(unsigned(addr(11 downto  2)));
    begin
      if pages(PAGE) = null
      then
        pages(PAGE) := new page_t'(others => x"00000000");
      end if;
      for b in be'range loop
        if be(b) = '1'
        then
          pages(PAGE)(WORD)(8*b+7 downto 8*b) := wdata(8*b+7 downto 8*b);
        end if;
      end loop;
    end procedure write;

    impure function load(file_name : string; base : word_t) return natural is
      file     f     : text open read_mode is file_name;
      variable l     : line;
      variable c     : character;
      variable word  : word_t;
      variable good  : boolean;
      variable addr  : unsigned(31 downto 0) := unsigned(base);
      variable count : natural := 0;
    begin
      while not endfile(f) loop
        readline(f, l);
        if l'length > 0 and l(l'left) = '@'
        then
          read (l, c);
          hread(l, word, good);
          addr := unsigned(word);
        else
          hread(l, word, good);
          if good
          then
            write(std_logic_vector(addr), word, "1111");
            addr  := addr + 4;
            count := count + 1;
          end if;
        end if;
      end loop;
      return count;
    end function load;

  end protected body sparse_mem_t;

end package body tb_WardRV_mem_pkg;
