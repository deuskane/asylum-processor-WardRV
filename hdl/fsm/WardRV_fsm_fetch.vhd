-------------------------------------------------------------------------------
-- Title      : WardRV Fetch Unit
-- Project    : WardRV
-------------------------------------------------------------------------------
-- Description: 
-- This module handles the Instruction Fetch (IF) stage.
-- It manages the handshake with the instruction memory and latches the 
-- incoming instruction into an Instruction Register (IR).
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-04-06  1.0      mrosiere Created
-- 2026-12-19  1.1      mrosiere Request not registered : it goes out in the
--                               cycle before S_FETCH_DECODE
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_pkg.all;

entity WardRV_fsm_fetch is
  port (
    clk_i           : in  std_logic;
    arst_b_i        : in  std_logic;

    -- Control from FSM
    imem_valid_i    : in  std_logic;                     -- Request (until the instruction is ready)
    pc_i            : in  std_logic_vector(31 downto 0); -- Address to fetch from
    
    -- Status to FSM
    imem_ready_o    : out std_logic;                     -- Memory acknowledged the request
    inst_r_o        : out std_logic_vector(31 downto 0); -- The fetched instruction

    -- Instruction Memory Interface (Bus)
    imem_ini_o      : out imem_ini_t;
    imem_tgt_i      : in  imem_tgt_t
  );
end entity WardRV_fsm_fetch;

architecture behavioural of WardRV_fsm_fetch is
begin

  -- The request goes out in the cycle before S_FETCH_DECODE (the cycle that
  -- writes the pc), and is held until the instruction is ready
  imem_ini_o.addr  <= pc_i;
  imem_ini_o.valid <= imem_valid_i;
  imem_ready_o     <= imem_tgt_i.ready;

  -- Instruction register
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' then
      inst_r_o     <= (others => '0');
    elsif rising_edge(clk_i) then
      if imem_valid_i = '1' and imem_tgt_i.ready = '1' then
        inst_r_o <= imem_tgt_i.inst;
      end if;
    end if;
  end process;

end architecture behavioural;
