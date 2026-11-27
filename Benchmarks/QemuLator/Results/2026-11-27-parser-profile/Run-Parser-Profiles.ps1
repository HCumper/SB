param([Parameter(Mandatory)][string]$Output)
# Profiles every timed parser on the two Q-emuLator snapshots and compares SB's and Turbo FAST's
# header builds. Run the two snapshots first (Run-Snapshot.ps1, see README). The paths are this
# machine's: the parser builds are the 25 and 26 November run directories.
$ErrorActionPreference = 'Stop'
$here = $PSScriptRoot
$repository = (Resolve-Path (Join-Path $here '..\..\..\..')).Path
$runs = 'C:\Source\codex-workspace\.scratch\parser-self-compile'
if (Test-Path -LiteralPath $Output) { throw "Refusing to reuse $Output" }
$generated = Join-Path $Output 'generated'
python (Join-Path $here 'prepare-parser-profiler.py') $repository $generated
if ($LASTEXITCODE -ne 0) { throw 'preparation failed' }
$fsx = Join-Path $generated 'Profile-Parser.fsx'
function Invoke-Profiler { dotnet fsi --exec $fsx @args 2>&1 | Where-Object { $_ -and $_ -notmatch 'Turbo IR warning' }; if ($LASTEXITCODE -ne 0) { throw "profiler failed: $args" } }

$bare = Join-Path $runs 'snapshot\drive'
$header = Join-Path $runs 'snapshot-509h\drive'
$maps = Join-Path $Output 'maps'
New-Item -ItemType Directory -Force -Path $maps | Out-Null

# Turbo's own parser compiles the header'd source: its IR is Turbo FAST's build of it.
Invoke-Profiler run $header "$runs\genuine\drive\pt" (Join-Path $Output 'header-ir')
Invoke-Profiler map-turbo (Join-Path $Output 'header-ir\ir-region.bin') "$runs\tv-509h-fast\drive\p509t" (Join-Path $maps 'turbo-fast-header.segments.json') 200 600
Invoke-Profiler map-sb "$runs\sb-509h\p509_sb_509h.bas" "$runs\sb-509h\p509s_509h" (Join-Path $maps 'sb-header.segments.json')

# The nine timed parsers, each compiling the bare source as in the timing runs.
$parsers = [ordered]@{ 'turbo-brief' = 'tb-brief'; 'sb-threaded' = 'sb-hir'; 'turbo-fast' = 'turbo-fast'; 'sb-full' = 'sb'
    'sb-ii-jj' = 'sb-imp\run1'; 'turbo-brief-header' = 'tv-509h\run1'; 'parser-task' = 'genuine'
    'sb-header' = 'sb-509h\run1'; 'turbo-fast-header' = 'tv-509h-fast\run1' }
foreach ($name in $parsers.Keys) {
    Invoke-Profiler run $bare "$runs\$($parsers[$name])\drive\pt" (Join-Path $Output "runs\$name")
}
# The emulated IR of the bare source must give Turbo's genuine 24 November object.
Invoke-Profiler map-turbo (Join-Path $Output 'runs\sb-header\ir-region.bin') "$runs\sb-509h\run1\drive\p509t" (Join-Path $Output 'bare-check.segments.json') 100 default
foreach ($name in 'sb-header', 'turbo-fast-header') {
    Invoke-Profiler run $bare "$runs\$($parsers[$name])\drive\pt" (Join-Path $Output "mapped\$name") (Join-Path $maps "$name.segments.json")
}
python (Join-Path $here 'compare-profiles.py') (Join-Path $Output 'runs') (Join-Path $Output 'mapped') $maps (Join-Path $generated 'runtime-map.json') |
    Tee-Object -FilePath (Join-Path $Output 'comparison.txt')
