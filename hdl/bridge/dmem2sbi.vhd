-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    : 
-------------------------------------------------------------------------------
-- File       : dmem2sbi.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description: 
-- This module implements a bridge between the internal dmem interface and 
-- the Simple Bus Interface (SBI). 
-- Since SBI is 8-bit wide and lacks byte enables, this bridge sequences 
-- 32-bit dmem requests into up to four 8-bit SBI transactions.
-- The initiator holds its request (valid, address, write flag, byte enables
-- and write data) until ready : the bridge reads them from the dmem interface
-- during the transfer, it only keeps the bytes read.
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-05-09  1.0      mrosiere Created
-- 2026-08-31  1.1      mrosiere LUT optimization: address concat instead of
--                               adder, merged wdata/rdata register, factored
--                               byte-enable mux
-- 2026-12-22  1.2      mrosiere No copy of the request : the initiator holds it
--                               until ready (addr_r, be_r, we_r removed ; the
--                               byte written is selected in the write data of
--                               the request, the data register only gathers
--                               the bytes read)
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.sbi_pkg.all;

entity dmem2sbi is
  port (
    clk_i      : in  std_logic;
    arst_b_i   : in  std_logic;

    -- dmem interface (Master side)
    dmem_ini_i : in  dmem_ini_t;
    dmem_tgt_o : out dmem_tgt_t;

    -- sbi interface (Slave side)
    sbi_ini_o  : out sbi_ini_t;
    sbi_tgt_i  : in  sbi_tgt_t 
  );
end entity dmem2sbi;

architecture behavioural of dmem2sbi is

  -- SBI Address width
  constant SBI_ADDR_WIDTH : integer := sbi_ini_o.addr'length;

  -- State machine to sequence 32-bit accesses into four 8-bit SBI transactions
  type state_t is (S_IDLE,      -- Wait for dmem request
                   S_TRANSFER,  -- Perform SBI byte-accesses
                   S_DONE);     -- Signal completion to dmem

  signal state_r      : state_t;
  signal state_r_next : state_t;

  -- Read data : the bytes read, each on its lane
  signal rdata_r      : std_logic_vector(31 downto 0);
  

  -- Current byte enable (single factored 4->1 mux)
  signal be_cur       : std_logic;

  signal cs           : std_logic;
  signal we           : std_logic;
  signal re           : std_logic;

  -- Counter to sequence through the 4 bytes
  signal be_sel_r      : std_logic_vector(3  downto 0);
  signal be_sel_r_next : std_logic_vector(3  downto 0);
  signal addr_byte     : unsigned(1  downto 0);

begin

  --------------------------------------------------------------------
  -- Current byte enable : one shared 4->1 mux reused everywhere
  --------------------------------------------------------------------
  be_cur <= or (dmem_ini_i.be and be_sel_r);

  --------------------------------------------------------------------
  -- Control Path
  --------------------------------------------------------------------
  process(all)
  begin
    state_r_next    <= state_r;
    be_sel_r_next   <= be_sel_r;
    
    case state_r is
      -- Wait for valid request from the processor
      when S_IDLE =>
        be_sel_r_next   <= (0=> '1',
                            others => '0');
        if dmem_ini_i.valid = '1' 
        then
          state_r_next <= S_TRANSFER;
        end if;

      -- Iterate through all 4 bytes of the 32-bit word
      when S_TRANSFER =>
        -- Advance when the byte is disabled (skip) OR the SBI handshake completes
        if be_cur = '0' or sbi_tgt_i.ready = '1'
        then
          if be_sel_r(3) = '1'
          then
            state_r_next <= S_DONE;
          else
            be_sel_r_next   <= be_sel_r(2 downto 0)&'0';
          end if;
          
        end if;

      -- Single cycle state to assert dmem_ready
      when S_DONE =>
        state_r_next <= S_IDLE;

      when others =>
        state_r_next <= S_IDLE;
    end case;
  end process;

  --------------------------------------------------------------------
  -- Datapath / Registers
  --------------------------------------------------------------------
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0'
    then
      state_r    <= S_IDLE;
      be_sel_r   <= (others => '0');
      rdata_r    <= (others => '0');
    elsif rising_edge(clk_i)
    then
      state_r    <= state_r_next;
      be_sel_r   <= be_sel_r_next;

      case state_r is
        when S_TRANSFER =>
          -- For Read transactions, sample the 8-bit SBI data into the correct
          -- byte lane of the data register.
          if (sbi_tgt_i.ready = '1' or be_cur = '0')
          then
            if dmem_ini_i.we = '0'
            then
              if (be_sel_r(0))
              then
                rdata_r(7  downto  0) <= sbi_tgt_i.rdata;
              end if;
              if (be_sel_r(1))
              then
                rdata_r(15 downto  8) <= sbi_tgt_i.rdata;
              end if;
              if (be_sel_r(2))
              then
                rdata_r(23 downto 16) <= sbi_tgt_i.rdata;
              end if;
              if (be_sel_r(3))
              then
                rdata_r(31 downto 24) <= sbi_tgt_i.rdata;
              end if;
            end if;
          end if;
        when others =>
          null;
      end case;

    end if;
  end process;

  --------------------------------------------------------------------
  -- SBI Output Mapping
  --------------------------------------------------------------------
  -- Word-aligned base address with the 2-bit byte index concatenated as the
  -- two LSBs. No adder is inferred: the byte index replaces bits 1..0 of the
  -- address of the request (the byte enables give the bytes of the access).

  -- LUT3
  addr_byte        <= "11" when be_sel_r(3) else
                      "10" when be_sel_r(2) else
                      "01" when be_sel_r(1) else
                      "00";

  sbi_ini_o.addr   <= std_logic_vector(resize(
                        unsigned(dmem_ini_i.addr(SBI_ADDR_WIDTH-1 downto 2)) & addr_byte,
                        SBI_ADDR_WIDTH));

  -- Multiplex the 32-bit write data of the request into 8-bit chunks for
  -- SBI : the byte of the lane selected (be_sel_r is one-hot)
  sbi_ini_o.wdata  <= dmem_ini_i.wdata(31 downto 24) when be_sel_r(3) else
                      dmem_ini_i.wdata(23 downto 16) when be_sel_r(2) else
                      dmem_ini_i.wdata(15 downto  8) when be_sel_r(1) else
                      dmem_ini_i.wdata( 7 downto  0);
  
  -- Enable SBI control signals only in TRANSFER state and if the specific
  -- byte is requested (be_cur reused, no extra mux).
  cs               <= '1' when state_r = S_TRANSFER and be_cur = '1' else '0';
  we               <=     dmem_ini_i.we;
  re               <= not dmem_ini_i.we;
                   
  sbi_ini_o.cs     <= cs;
  sbi_ini_o.we     <= we;
  sbi_ini_o.re     <= re;

  --------------------------------------------------------------------
  -- dmem Output Mapping
  --------------------------------------------------------------------
  dmem_tgt_o.rdata <= rdata_r;

  -- Ready is only pulsed for one cycle after all sub-transactions are finished
  dmem_tgt_o.ready <= '1' when state_r = S_DONE else '0';
  dmem_tgt_o.err   <= '0'; -- Errors not handled in this version

end architecture behavioural;
