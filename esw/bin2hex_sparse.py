#!/usr/bin/env python3
"""
Binary -> sparse program file of tb_WardRV (tb_WardRV_mem_pkg) : one 32-bit
word per line. A run of at least 64 identical words 0 or nop (gap between two
sections, filler between a jump and its target) is skipped : the next word
comes after a line @<byte address>. tb_WardRV reads a word never written as 0,
and fetches it as a nop : a test may run through the nop filler (ACT4 rv32e
branches and jal), never through a gap.

usage : bin2hex_sparse.py <binary> <base address> > <hex>
"""
import itertools
import struct
import sys

FILLER  = (0x00000000, 0x00000013)  # 0, nop
MIN_RUN = 64                        # Words

with open(sys.argv[1], "rb") as f:
    data = f.read()
addr    = int(sys.argv[2], 0)
data   += bytes(-len(data) % 4)
skipped = False

for word, run in itertools.groupby(w for w, in struct.iter_unpack("<I", data)):
    count = len(list(run))
    if word in FILLER and count >= MIN_RUN:
        skipped = True
    else:
        if skipped:
            print(f"@{addr:08x}")
            skipped = False
        for _ in range(count):
            print(f"{word:08x}")
    addr += 4 * count
