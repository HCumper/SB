# SB quick start for Windows x64

Extract the ZIP to a writable directory and open PowerShell there. The package includes the Windows runtime, two BASIC examples and the QDOS code generator.

```powershell
.\SB.exe --version
.\SB.exe --help
.\SB.exe .\examples\hello.bas .\hello_exe false turbo
```

In Q-emuLator, attach the extracted directory to microdrive slot 1. At the SuperBASIC prompt enter `EXEC_W mdv1_hello_exe`. The program prints `Hello from SB`. Keep the generated file intact when transferring it so its QDOS executable header is preserved.

To try a larger program, compile the included concordance in both modes.

```powershell
.\SB.exe .\examples\concordance.bas .\con_native false turbo
.\SB.exe .\examples\concordance.bas .\con_thread false turbo --no-native-regions
```

Run `EXEC_W mdv1_con_native` and `EXEC_W mdv1_con_thread`. Each prints `concordance:7936`. Native regions, HIR optimization and local register allocation are enabled by default.

For source written for the original Turbo compiler, add `--turbo-arguments`. Under SB's default rules, assigning to a formal parameter can change a caller's matching variable. Turbo mode passes ordinary scalar parameters by value and retains references for arrays and parameters named by a `REFERENCE` directive.
