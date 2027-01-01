#-----------------------------------------------------------------------------
# Title      : GDB scenario of the WardRV co-simulation, 2 harts
# Project    : Asylum
#-----------------------------------------------------------------------------
# File       : scenario_2h.py
# Author     : mrosiere
#-----------------------------------------------------------------------------
# Description: gdb-multiarch -batch -x scenario_2h.py, on the GDB server of
#              OpenOCD (wardrv_2h.cfg) connected to tb_WardRV_openocd with
#              NB_HART = 2 (firmware esw/openocd : hart 0 runs main, hart 1
#              other_main). Each hart is a thread of GDB :
#                registers of each hart, software and hardware breakpoint of
#                each hart (the other one halts too), step of one hart alone,
#                memory while the harts run
#              Prints ok / ERROR for each check, then SCENARIO PASS / FAIL.
#              Generic helpers in gdb_lib.py (next to this file).
#-----------------------------------------------------------------------------
# Copyright (c) 2027
#-----------------------------------------------------------------------------
# Revisions  :
# Date        Version  Author   Description
# 2027-01-01  1.0      mrosiere Created
#-----------------------------------------------------------------------------

import os
import sys
import gdb

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from   gdb_lib import check, run, u32, flush, monitor_value, mdw, cause
from   gdb_lib import connect, halt, resume, openocd_log, main
from   gdb_lib import EBREAK, TRIGGER, HALTREQ, STEP, RESETHALTREQ

NB_HART       = 2
HARTID        = 0x900DC0DE                         # tb_WardRV_openocd : hart 0
RESET_ADDR    = 0x80000000
HALTSUM0      = 0x40                               # DMI address

#--------------------------------------------
#--------------------------------------------
def select(hart):
    """Select the thread of a hart (thread 1 : hart 0)"""
    run(f"thread {hart + 1}")

#--------------------------------------------
#--------------------------------------------
def selected():
    """
    :return: the hart of the selected thread (the one that stopped)
    """
    return gdb.selected_thread().num - 1

#--------------------------------------------
# Steps
#--------------------------------------------
def step_connect():
    connect("openocd/fw/fw.elf")
    check(openocd_log().count("Examined RISC-V core") == NB_HART, f"{NB_HART} RISC-V cores examined")
    run("info threads")
    check(len(gdb.selected_inferior().threads()) == NB_HART, f"{NB_HART} threads")
    check(monitor_value(f"riscv dmi_read {HALTSUM0:#x}") == 3, "haltsum0 : 2 harts halted")

#--------------------------------------------
#--------------------------------------------
def step_reset_halt():
    run("monitor reset halt")
    flush()
    for hart in range(NB_HART):
        select(hart)
        check(u32("$pc") == RESET_ADDR and cause() in (HALTREQ, RESETHALTREQ), f"hart {hart} : pc = 0x{RESET_ADDR:08X} after reset halt")
        check(u32("$mhartid") == HARTID + hart, f"hart {hart} : mhartid = 0x{HARTID + hart:08X}")

#--------------------------------------------
#--------------------------------------------
def step_registers():
    for hart in range(NB_HART):
        select(hart)
        run(f"set $s1 = {0x11110000 + hart:#x}")
        run(f"set $mscratch = {0x22220000 + hart:#x}")
    flush()
    for hart in range(NB_HART):
        select(hart)
        check(u32("$s1") == 0x11110000 + hart and u32("$mscratch") == 0x22220000 + hart, f"hart {hart} : its own s1 and mscratch")

#--------------------------------------------
#--------------------------------------------
def step_breakpoints():
    # Each function is executed by one hart : the breakpoint tells which one
    # stopped, the other one is halted by OpenOCD. It runs until OpenOCD sees
    # the stop : each breakpoint starts from the reset (bp_func has 8 calls)
    for command, reason in (("tbreak", EBREAK), ("thbreak", TRIGGER)):
        for function, hart in (("bp_func", 0), ("other_func", 1)):
            run("monitor reset halt")
            flush()
            run(f"{command} {function}")
            addr = int(gdb.breakpoints()[-1].locations[0].address)
            run("continue")
            check(selected() == hart and u32("$pc") == addr and cause() == reason, f"{command} {function} : hart {hart} stops, dcsr.cause {reason}")
            select(1 - hart)
            check(cause() == HALTREQ, f"hart {1 - hart} halted too, dcsr.cause haltreq")

#--------------------------------------------
#--------------------------------------------
def step_stepping():
    # One hart steps (dcsr.step), the other one does not move
    for hart in range(NB_HART):
        select(1 - hart)
        other = (u32("$pc"), cause())
        select(hart)
        pc    = u32("$pc")
        run(f"monitor targets riscv.hart{hart}")
        run("monitor step")
        flush()
        select(hart)
        check(u32("$pc") != pc and cause() == STEP, f"monitor step : hart {hart} moves, dcsr.cause step")
        select(1 - hart)
        check((u32("$pc"), cause()) == other, f"monitor step : hart {1 - hart} keeps its pc and dcsr.cause")

#--------------------------------------------
#--------------------------------------------
def step_running():
    # Both harts run : System Bus Access
    addr = u32("(unsigned int)&other_ticks")
    resume()
    check(monitor_value(f"riscv dmi_read {HALTSUM0:#x}") == 0, "haltsum0 : 2 harts running")
    run("monitor riscv set_mem_access sysbus")
    first = mdw(addr)
    check(first is not None and mdw(addr) > first, "other_ticks read while the harts run")
    halt()
    check(monitor_value(f"riscv dmi_read {HALTSUM0:#x}") == 3, "haltsum0 : 2 harts halted")

#--------------------------------------------
# Main
#--------------------------------------------
main([step_connect, step_reset_halt, step_registers, step_breakpoints, step_stepping, step_running])
