## DUT Configuration for the WardRV

ACT4 configuration (riscv-arch-test 4.1.0, Sail 0.13.1) :

- `test_config.yaml` : ACT framework configuration
- `wardrv.yaml`      : UDB configuration (I 2.1, Zicsr 2.0, Sm 1.13.0, MXLEN 32)
- `sail.json`        : Sail reference model configuration
- `rvmodel_macros.h` : DUT specific macros (halt, console)
- `link.ld`          : linker script (code at 0x4000)

`rvtest_config.h` and `rvtest_config.svh` are generated from `wardrv.yaml` by the framework.

To build the ELFs, run from `esw/compliance_act4` :

```
$ make full
```

which calls the framework with :

```
$ make CONFIG_FILES=<path>/config/wardrv/test_config.yaml EXTENSIONS=I,Zicsr
```

If EXTENSIONS is left blank, the tests of all the extensions of the UDB config are built.

The RV32E suite (`make full BASE=rv32e`) uses a copy of this directory, with
`base.E` for Sail (rule `config` of the Makefile).

The M suite (`make full EXT=m`, `EXTENSIONS=M,Zmmul`) and the C suite
(`make full EXT=c`, `EXTENSIONS=Zca,Zicsr`) use a copy of this directory too, with
the extension added to `wardrv.yaml` (M 2.0 and Zmmul 1.0.0, or C 2.0 and Zca 1.0.0,
and the parameter `MUTABLE_MISA_M` or `MUTABLE_MISA_C`) and supported in `sail.json`.
The Zicsr tests depend on the configuration (`mepc` has one bit more with C).
