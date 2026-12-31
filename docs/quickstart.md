# SB for Windows and the Sinclair QL

SB is a compiler and interpreter for SuperBASIC and Structured SuperBASIC. You can use it on Windows to turn a BASIC source file into a program that runs under QDOS on the QL or an emuLator. It can also interpret source on Windows and generate C or C#.

## Compile and run your first QL program

1. Download `SB-win-x64.zip` from the [SB 1.3.0 release](https://github.com/HCumper/SB/releases/tag/v1.3.0). Extract it to a writable folder and open PowerShell there. The ZIP includes the Windows runtime, compiler, and examples.
2. Run these commands in PowerShell.

   ```powershell
   .\SB.exe --version
   .\SB.exe .\examples\hello.bas .\hello_exe false turbo
   ```

   This creates `hello_exe` in the extracted folder. The `false` argument turns off verbose compiler output. The `turbo` argument selects a QDOS executable.

3. In Q-emuLator, attach that folder to microdrive slot 1. At the **SuperBASIC prompt**, run the executable.

   ```basic
   EXEC_W mdv1_hello_exe
   ```

   The QL screen displays `Hello from SB`. To compile your own program, substitute its `.bas`, `.sb`, or `.ssb` input and choose an output name. Keep the executable's QDOS file header intact when transferring it.

## Try a larger program

The supplied concordance counts and sorts words. In PowerShell, compile the same source with the default native code generation and with the threaded fallback.

```powershell
.\SB.exe .\examples\concordance.bas .\con_native false turbo
.\SB.exe .\examples\concordance.bas .\con_thread false turbo --no-native-regions
```

At the QL prompt, run `EXEC_W mdv1_con_native` and `EXEC_W mdv1_con_thread`. Each prints `concordance:7936`.

Use `.\SB.exe --help` to see the other outputs and options. For source written for the original Turbo compiler, `--turbo-arguments` passes ordinary scalar parameters by value, and `--extensions=<names|file>` names the [toolkit keywords](turbo-dialect.md#toolkit-keywords) it calls that SB does not know. `--extensions=*` takes every procedure and function the program does not define as one. A line such as `REMark %%win1_movemem_cde,0,12` [builds a file of extensions into the program](../README.md#extensions-built-into-the-program), as in Turbo. Under SB's default rules, assigning to a formal parameter can change the caller's matching variable.

## Build a generated C program on Windows

With MinGW-w64 GCC on your `PATH`, run these commands from the extracted ZIP.

```powershell
.\SB.exe .\examples\hello.bas .\hello.c false c
gcc -std=c11 -O2 -I .\examples\cport .\hello.c .\sbruntime_c.c .\examples\cport\cport.c -lm -o .\hello-c.exe
.\hello-c.exe
```

This prints `Hello from SB`. The bundled Cport companion supports console input and output and local file channels on Windows. QL screen commands, directory listings and direct QL memory access require a Cport implementation for the target environment.
