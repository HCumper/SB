param([Parameter(Mandatory)][string]$Run)
$ErrorActionPreference='Stop'
Set-Location C:\Source\SB
# A fresh whole-collection GoldCard run: prepared inputs and verified Turbo FAST captures
# from the 24 November run directory, SB jobs rebuilt by the current compiler.
$source='C:\Source\codex-workspace\.scratch\sb-steps-goldcard\qemulator'
$compiler='C:\Source\SB\SB\bin\Debug\net10.0\SB.dll'
if (Test-Path -LiteralPath $Run) { throw "Refusing to reuse $Run" }
New-Item -ItemType Directory -Path (Join-Path $Run 'drive') | Out-Null
foreach ($file in @('plan.json','benchmark.QCF','compile.QCF','compile-commands.json','turbo-provenance.json')) {
    Copy-Item -LiteralPath (Join-Path $source $file) -Destination $Run
}
Get-ChildItem -LiteralPath $source -File | Where-Object { $_.Name -match '^b\d\d_(sb|common)\.bas$' } | Copy-Item -Destination $Run
# Turbo inputs, captures and reports, the tools and the runner. No SB jobs, samples or markers.
Get-ChildItem -LiteralPath (Join-Path $source 'drive') -File |
    Where-Object { $_.Name -match '^b\d\d(_bas|_ir|_report|t)$' -or $_.Name -in @('parser_task','codegen_task','pollclock','ttk','run_boot','runner_bas') } |
    Copy-Item -Destination (Join-Path $Run 'drive')
foreach ($file in @('benchmark.QCF','compile.QCF')) {
    $text=(Get-Content -LiteralPath (Join-Path $Run $file) -Raw).Replace($source,$Run)
    [IO.File]::WriteAllText((Join-Path $Run $file),$text,[Text.Encoding]::ASCII)
}
$plan=Get-Content -LiteralPath (Join-Path $Run 'plan.json') -Raw | ConvertFrom-Json
foreach ($case in $plan.benchmarks) {
    foreach ($suffix in @('_bas','t','_ir','_report')) {
        $name="drive\$($case.tag)$suffix"
        if ((Get-FileHash -LiteralPath (Join-Path $Run $name)).Hash -ne (Get-FileHash -LiteralPath (Join-Path $source $name)).Hash) { throw "Copy mismatch: $name" }
    }
}
Write-Output "Copied inputs and $($plan.benchmarks.Count) verified Turbo FAST captures to $Run"
dotnet fsi --exec Benchmarks\QemuLator\Inspect-Turbo.fsx $Run
if ($LASTEXITCODE -ne 0) { throw 'Turbo native verification failed.' }
.\Benchmarks\QemuLator\Build-SB.ps1 -RunDirectory $Run -CompilerDll $compiler
.\Benchmarks\QemuLator\Use-TimingBoot.ps1 -RunDirectory $Run
.\Benchmarks\QemuLator\Save-Metadata.ps1 -RunDirectory $Run -CompilerDll $compiler
Copy-Item -LiteralPath (Join-Path $Run 'configuration.json') -Destination (Join-Path $Run 'configuration-before-run.json') -Force
Write-Output "Prepared $Run"
