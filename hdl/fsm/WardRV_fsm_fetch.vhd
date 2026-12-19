-------------------------------------------------------------------------------
-- Title      : WardRV Fetch Unit
-- Project    : WardRV
-------------------------------------------------------------------------------
-- Description: 
-- This module handles the Instruction Fetch (IF) stage.
-- It manages the handshake with the instruction memory and latches the 
-- incoming instruction into an Instruction Register (inst_r, inst_o). The
-- register file reads rs1 when the instruction arrives : rs1_re_o / rs1_addr_o
-- come from the instruction memory (bypass of inst_r, written at the end of
-- this cycle).
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-04-06  1.0      mrosiere Created
-- 2026-12-19  1.1      mrosiere Request not registered : it goes out in the
--                               cycle before S_FETCH_DECODE
-- 2026-12-19  1.2      mrosiere rs1_re_o, rs1_addr_o : rs1 of the instruction
--                               that arrives (was in WardRV_fsm)
-------------------------------------------------------------------------------
library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.WardRV_pkg.all;
use     asylum.WardRV_decode_pkg.all;

entity WardRV_fsm_fetch is
  generic (
    ZICSR           : boolean := true                    -- Zicsr : the CSR instructions read rs1
  );
  port (
    clk_i           : in  std_logic;                     -- Clock
    arst_b_i        : in  std_logic;                     -- Asynchronous reset, active low

    -- Control from FSM
    imem_valid_i    : in  std_logic;                     -- Request (until the instruction is ready)
    pc_i            : in  std_logic_vector(31 downto 0); -- Address to fetch from

    -- Status to FSM
    imem_ready_o    : out std_logic;                     -- Memory acknowledged the request
    inst_o          : out std_logic_vector(31 downto 0); -- The instruction (instruction register)
    rs1_re_o        : out std_logic;                     -- The instruction that arrives reads rs1
    rs1_addr_o      : out std_logic_vector(4 downto 0);  -- rs1 of the instruction that arrives

    -- Instruction Memory Interface (Bus)
    imem_ini_o      : out imem_ini_t;                    -- Request
    imem_tgt_i      : in  imem_tgt_t                     -- Instruction, ready
  );
end entity WardRV_fsm_fetch;

architecture behavioural of WardRV_fsm_fetch is
  signal inst_r     : std_logic_vector(31 downto 0);     -- Instruction register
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
      inst_r     <= (others => '0');
    elsif rising_edge(clk_i) then
      if imem_valid_i = '1' and imem_tgt_i.ready = '1' then
        inst_r <= imem_tgt_i.inst;
      end if;
    end if;
  end process;

  inst_o           <= inst_r;

  -- Bypass : rs1 of the instruction that arrives (written in inst_r at the
  -- end of the cycle)
  rs1_re_o         <= reads_rs1(imem_tgt_i.inst, ZICSR) and imem_tgt_i.ready;
  rs1_addr_o       <= imem_tgt_i.inst(19 downto 15);

end architecture behavioural;
