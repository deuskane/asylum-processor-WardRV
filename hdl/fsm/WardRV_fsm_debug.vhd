-------------------------------------------------------------------------------
-- Title      : WardRV
-- Project    :
-------------------------------------------------------------------------------
-- File       : WardRV_fsm_debug.vhd
-- Author     : Mathieu Rosiere
-------------------------------------------------------------------------------
-- Description:
-- Debug support of the WardRV FSM core (Debug Spec 1.0 chapter 4, Sdext) :
-- what the core does for the Debug Module (WardRV_dbg_dm).
--  * Debug mode (4.1) : the core executes the debug ROM, the abstract
--    commands and the program buffer at 0xFFFF_F800. Interrupts are masked,
--    triggers are off, ebreak goes back to 0xFFFF_F800, dret leaves debug
--    mode at dpc. An instruction that raises an exception is abandoned (the
--    FSM goes to S_DEBUG) and the core goes to the exception entry of the
--    ROM (0xFFFF_F830, pc written in S_DEBUG : the Debug Module sets
--    abstractcs.cmderr to 3).
--  * CSRs (4.9), in debug mode only : dcsr (debugver 4, ebreakm, stepie,
--    cause, step, prv 3), dpc, dscratch0.
--  * Debug mode entry, pc <= 0xFFFF_F800 (cause, dpc) :
--      before an instruction (EXECUTE, the instruction is abandoned) :
--        trigger (2), ebreak with dcsr.ebreakm (1)                  dpc = pc
--      before the first instruction after the reset (RESET) :
--        resethaltreq (5), haltreq (3)                               dpc = pc
--      after an instruction (WRITEBACK, or TRAP when it takes an interrupt) :
--        haltreq (3), then dcsr.step (4)                             dpc = next pc
--  * dcsr.step : DRET runs one instruction, then debug mode. Interrupts are
--    masked during the step if dcsr.stepie = 0.
--  * Breakpoint exception (EBREAK_EXCEPTION) : ebreak without dcsr.ebreakm,
--    or a trigger of M-mode, traps in EXECUTE (mcause 3, mepc = pc).
--  * Triggers (NB_TRIGGERS, chapter 5) : WardRV_fsm_trigger, address ranges
--    with TRIGGER_RANGE_ENABLE.
-- With DEBUG_ENABLE and EBREAK_EXCEPTION false, every output is '0'.
-------------------------------------------------------------------------------
-- Copyright (c) 2026
-------------------------------------------------------------------------------
-- Revisions  :
-- Date        Version  Author   Description
-- 2026-11-17  1.0      mrosiere Created
-- 2026-11-18  1.1      mrosiere TRIGGER_RANGE_ENABLE
-- 2026-12-19  1.2      mrosiere csr_valid_o : the trigger CSRs (with triggers)
--                               out of the debug mode
-- 2026-12-20  1.3      mrosiere csr_valid_o : dcsr, dpc and dscratch0 in debug
--                               mode (an illegal instruction is a NOP there)
-- 2026-12-20  1.4      mrosiere exc_i : exception in debug mode, pc <= exception
--                               entry of the ROM in the next cycle (S_DEBUG ;
--                               instead of a NOP)
-- 2026-12-21  1.5      mrosiere Generic C : dpc(1) writable (IALIGN = 16)
-- 2026-12-22  1.6      mrosiere pc_reenter_o : pc_we_o of S_DEBUG, a register
--                               (select of the debug pc in the address of the
--                               instruction request)
-- 2026-12-22  1.7      mrosiere state_is_memory_i : the load / store triggers
--                               fire in the first cycle of S_MEMORY
-------------------------------------------------------------------------------

library ieee;
use     ieee.std_logic_1164.all;
use     ieee.numeric_std.all;

library asylum;
use     asylum.logic_pkg.all;
use     asylum.RV_pkg.all;
use     asylum.WardRV_debug_pkg.all;

entity WardRV_fsm_debug is
  generic (
    DEBUG_ENABLE         : boolean := false                        -- Debug mode
   ;NB_TRIGGERS          : natural := 0                            -- Triggers (with DEBUG_ENABLE)
   ;EBREAK_EXCEPTION     : boolean := false                        -- Breakpoint exception
   ;RESETHALTREQ_ENABLE  : boolean := false                        -- Halt on reset request
   ;TRIGGER_RANGE_ENABLE : boolean := false                        -- Triggers : match >= / < and chain
   ;C                    : boolean := false                        -- C extension : dpc(1) writable (IALIGN = 16)
  );
  port (
    clk_i               : in  std_logic
   ;arst_b_i            : in  std_logic
    -- FSM state
   ;state_is_reset_i    : in  std_logic
   ;state_is_execute_i  : in  std_logic
   ;state_is_memory_i   : in  std_logic                           -- First cycle of S_MEMORY : the load / store triggers (mem_*_i)
   ;state_is_writeback_i: in  std_logic
   ;state_is_trap_i     : in  std_logic
    -- Instruction
   ;pc_i                : in  std_logic_vector(32-1 downto 0)     -- RESET_ADDR in RESET
   ;pc_next_i           : in  std_logic_vector(32-1 downto 0)     -- Next pc (WRITEBACK, TRAP)
   ;inst_is_ebreak_i    : in  std_logic
   ;inst_is_dret_i      : in  std_logic
   ;exc_i               : in  std_logic                           -- EXECUTE : exception in debug mode (the FSM goes to S_DEBUG)
   ;mem_req_i           : in  std_logic                           -- Load / store
   ;mem_we_i            : in  std_logic
   ;mem_addr_i          : in  std_logic_vector(32-1 downto 0)     -- Address (first cycle of S_MEMORY : a register)
   ;irq_i               : in  std_logic                           -- Interrupt taken after WRITEBACK
    -- CSR
   ;csr_addr_i          : in  std_logic_vector(12-1 downto 0)
   ;csr_we_i            : in  std_logic
   ;csr_wdata_i         : in  std_logic_vector(32-1 downto 0)
   ;csr_rdata_o         : out std_logic_vector(32-1 downto 0)     -- 0 : not a debug CSR
   ;csr_valid_o         : out std_logic                           -- csr_addr_i is a CSR of the debug unit
    -- Debug Module
   ;dbg_hart_req_i      : in  dbg_hart_req_t
    -- To the FSM
   ;debug_mode_o        : out std_logic
   ;irq_mask_o          : out std_logic                           -- Interrupts masked
   ;exception_o         : out std_logic                           -- EXECUTE : breakpoint exception
   ;trap_bkpt_o         : out std_logic                           -- TRAP : the trap is a breakpoint
   ;pc_we_o             : out std_logic                           -- pc <= pc_o
   ;pc_reenter_o        : out std_logic                           -- pc_we_o of S_DEBUG (after an exception in debug mode) : a register
   ;pc_o                : out std_logic_vector(32-1 downto 0)
  );
end entity WardRV_fsm_debug;

architecture rtl of WardRV_fsm_debug is

  signal   debug_mode_r      : std_logic;
  signal   step_pending_r    : std_logic;                         -- DRET with dcsr.step
  signal   dcsr_ebreakm_r    : std_logic;
  signal   dcsr_stepie_r     : std_logic;
  signal   dcsr_step_r       : std_logic;
  signal   dcsr_cause_r      : std_logic_vector(2 downto 0);
  signal   dpc_r             : std_logic_vector(32-1 downto 0);
  constant DPC_MASK          : std_logic_vector(32-1 downto 0) := mux2(C, x"FFFFFFFE", x"FFFFFFFC"); -- IALIGN = 32, 16 with C
  signal   dscratch0_r       : std_logic_vector(32-1 downto 0);
  signal   exception         : std_logic;
  signal   trap_bkpt_r       : std_logic;
  signal   csr_rdata_debug   : std_logic_vector(32-1 downto 0);
  signal   csr_rdata_trigger : std_logic_vector(32-1 downto 0);

  signal   haltreq           : std_logic;
  signal   resethaltreq      : std_logic;
  signal   trig_hit          : std_logic;
  signal   trig_hit_debug    : std_logic;
  signal   trig_time         : std_logic;                         -- A trigger can fire : end of S_EXECUTE (execute), first cycle of S_MEMORY (load / store)

  -- Debug mode entries and exits
  signal   trigger_enter     : std_logic;
  signal   ebreak_enter      : std_logic;
  signal   reset_enter       : std_logic;
  signal   after_inst        : std_logic;                         -- End of an instruction
  signal   halt_enter        : std_logic;
  signal   step_enter        : std_logic;
  signal   enter             : std_logic;
  signal   ebreak_reenter    : std_logic;                         -- ebreak in debug mode
  signal   dret              : std_logic;
  signal   exc_reenter_r     : std_logic;                         -- S_DEBUG after an exception in debug mode

begin  -- architecture rtl

  haltreq      <= dbg_hart_req_i.haltreq      when DEBUG_ENABLE                        else '0';
  resethaltreq <= dbg_hart_req_i.resethaltreq when DEBUG_ENABLE and RESETHALTREQ_ENABLE else '0';

  -----------------------------------------------------------------------------
  -- Triggers
  -----------------------------------------------------------------------------
  gen_trigger : if DEBUG_ENABLE and NB_TRIGGERS > 0
  generate
    ins_trigger : entity asylum.WardRV_fsm_trigger
      generic map
      (NB_TRIGGERS          => NB_TRIGGERS
      ,EBREAK_EXCEPTION     => EBREAK_EXCEPTION
      ,TRIGGER_RANGE_ENABLE => TRIGGER_RANGE_ENABLE
      )
      port map
      (clk_i                => clk_i
      ,arst_b_i             => arst_b_i
      ,debug_mode_i         => debug_mode_r
      ,csr_addr_i           => csr_addr_i
      ,csr_we_i             => csr_we_i
      ,csr_wdata_i          => csr_wdata_i
      ,csr_rdata_o          => csr_rdata_trigger
      ,pc_i                 => pc_i
      ,mem_req_i            => mem_req_i
      ,mem_we_i             => mem_we_i
      ,mem_addr_i           => mem_addr_i
      ,hit_o                => trig_hit
      ,hit_debug_o          => trig_hit_debug
      );
  end generate gen_trigger;

  gen_trigger_b : if not (DEBUG_ENABLE and NB_TRIGGERS > 0)
  generate
    csr_rdata_trigger <= (others => '0');
    trig_hit          <= '0';
    trig_hit_debug    <= '0';
  end generate gen_trigger_b;

  -----------------------------------------------------------------------------
  -- Debug mode entries (priority : the first one wins)
  -----------------------------------------------------------------------------
  -- Before the instruction (EXECUTE)
  trig_time      <= state_is_execute_i or state_is_memory_i;
  trigger_enter  <= trig_time and trig_hit and trig_hit_debug;
  ebreak_enter   <= state_is_execute_i and inst_is_ebreak_i and dcsr_ebreakm_r and not trig_hit and not debug_mode_r;
  -- Before the first instruction (RESET)
  reset_enter    <= state_is_reset_i   and (haltreq or resethaltreq);
  -- After the instruction : end of WRITEBACK, or TRAP when an interrupt is taken
  after_inst     <= ((state_is_writeback_i and not irq_i) or state_is_trap_i) and not debug_mode_r;
  halt_enter     <= after_inst and haltreq;
  step_enter     <= after_inst and step_pending_r;

  enter          <= trigger_enter or ebreak_enter or reset_enter or halt_enter or step_enter;

  -- In debug mode : ebreak parks the hart in the debug ROM again, dret leaves
  ebreak_reenter <= state_is_execute_i and inst_is_ebreak_i and debug_mode_r;
  dret           <= state_is_execute_i and inst_is_dret_i   and debug_mode_r;

  -- An exception in debug mode : the instruction is abandoned, the FSM goes
  -- to S_DEBUG, where the pc gets the exception entry of the ROM (it tells
  -- the Debug Module : abstractcs.cmderr = 3). The pc is written one cycle
  -- later from a register : the exception condition (decoder, ALU) does not
  -- reach the instruction request
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' or not DEBUG_ENABLE
    then
      exc_reenter_r <= '0';
    elsif rising_edge(clk_i)
    then
      exc_reenter_r <= state_is_execute_i and exc_i and debug_mode_r;
    end if;
  end process;

  pc_we_o        <= enter or ebreak_reenter or dret or exc_reenter_r;
  pc_reenter_o   <= exc_reenter_r;
  pc_o           <= dpc_r                                                         when dret          = '1' else
                    std_logic_vector(unsigned(DBG_MEM_BASE) + DBG_ROM_EXCEPTION) when exc_reenter_r = '1' else
                    DBG_MEM_BASE;

  -----------------------------------------------------------------------------
  -- Breakpoint exception (EXECUTE), its cause is used in TRAP
  -----------------------------------------------------------------------------
  exception      <= not debug_mode_r and
                    ((trig_time and trig_hit and not trig_hit_debug) or
                     (state_is_execute_i and inst_is_ebreak_i and not dcsr_ebreakm_r and not trig_hit)) when EBREAK_EXCEPTION else
                    '0';

  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' or not EBREAK_EXCEPTION
    then
      trap_bkpt_r <= '0';
    elsif rising_edge(clk_i)
    then
      if trig_time = '1'
      then
        trap_bkpt_r <= exception;
      end if;
    end if;
  end process;

  trap_bkpt_o    <= trap_bkpt_r;

  -----------------------------------------------------------------------------
  -- Debug mode and debug CSRs
  -----------------------------------------------------------------------------
  -- Without DEBUG_ENABLE the registers keep their reset value
  process(clk_i, arst_b_i)
  begin
    if arst_b_i = '0' or not DEBUG_ENABLE
    then
      debug_mode_r   <= '0';
      step_pending_r <= '0';
      dcsr_ebreakm_r <= '0';
      dcsr_stepie_r  <= '0';
      dcsr_step_r    <= '0';
      dcsr_cause_r   <= (others => '0');
      dpc_r          <= (others => '0');
      dscratch0_r    <= (others => '0');
    elsif rising_edge(clk_i)
    then
      if enter = '1'
      then
        debug_mode_r   <= '1';
        step_pending_r <= '0';
        if trigger_enter = '1' or ebreak_enter = '1' or reset_enter = '1'
        then
          dpc_r        <= pc_i;
        else
          dpc_r        <= pc_next_i;
        end if;
        if    trigger_enter = '1'
        then
          dcsr_cause_r <= DCSR_CAUSE_TRIGGER;
        elsif ebreak_enter  = '1'
        then
          dcsr_cause_r <= DCSR_CAUSE_EBREAK;
        elsif resethaltreq  = '1' and reset_enter = '1'
        then
          dcsr_cause_r <= DCSR_CAUSE_RESETHALTREQ;
        elsif haltreq       = '1'
        then
          dcsr_cause_r <= DCSR_CAUSE_HALTREQ;
        else
          dcsr_cause_r <= DCSR_CAUSE_STEP;
        end if;
      elsif dret = '1'
      then
        debug_mode_r   <= '0';
        step_pending_r <= dcsr_step_r;
      end if;

      if csr_we_i = '1' and debug_mode_r = '1'
      then
        case csr_addr_i is
          when CSR_DCSR      =>
            dcsr_ebreakm_r <= csr_wdata_i(15);
            dcsr_stepie_r  <= csr_wdata_i(11);
            dcsr_step_r    <= csr_wdata_i(2);
          when CSR_DPC       => dpc_r       <= csr_wdata_i and DPC_MASK;
          when CSR_DSCRATCH0 => dscratch0_r <= csr_wdata_i;
          when others        => null;
        end case;
      end if;
    end if;
  end process;

  process(all)
  begin
    csr_rdata_debug <= (others => '0');
    if debug_mode_r = '1'
    then
      case csr_addr_i is
        when CSR_DCSR      =>
          csr_rdata_debug(31 downto 28) <= "0100";                -- debugver 4
          csr_rdata_debug(15)           <= dcsr_ebreakm_r;
          csr_rdata_debug(11)           <= dcsr_stepie_r;
          csr_rdata_debug( 8 downto  6) <= dcsr_cause_r;
          csr_rdata_debug(2)            <= dcsr_step_r;
          csr_rdata_debug( 1 downto  0) <= "11";                  -- prv : M-mode
        when CSR_DPC       => csr_rdata_debug <= dpc_r;
        when CSR_DSCRATCH0 => csr_rdata_debug <= dscratch0_r;
        when others        => null;
      end case;
    end if;
  end process;

  -----------------------------------------------------------------------------
  -- Outputs
  -----------------------------------------------------------------------------
  csr_rdata_o  <= csr_rdata_debug or csr_rdata_trigger;
  -- CSRs of the debug unit : the trigger CSRs (tselect to tinfo) when there
  -- are triggers, dcsr, dpc and dscratch0 in debug mode only (an other
  -- address is an illegal instruction : abstractcs.cmderr 3 in debug mode,
  -- an exception out of it)
  csr_valid_o  <= '1' when DEBUG_ENABLE and
                           ((NB_TRIGGERS > 0 and
                             csr_addr_i(11 downto 4) = CSR_TSELECT(11 downto 4) and
                             unsigned(csr_addr_i(3 downto 0)) <= 4) or
                            (debug_mode_r = '1' and
                             (csr_addr_i = CSR_DCSR or csr_addr_i = CSR_DPC or
                              csr_addr_i = CSR_DSCRATCH0))) else
                  '0';
  debug_mode_o <= debug_mode_r;
  exception_o  <= exception;
  irq_mask_o   <= debug_mode_r or (step_pending_r and not dcsr_stepie_r);

end architecture rtl;
