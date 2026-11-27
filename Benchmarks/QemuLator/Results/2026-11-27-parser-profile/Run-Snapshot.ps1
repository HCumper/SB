param([Parameter(Mandatory)][string]$Run, [int]$TimeoutMinutes = 15)
# Runs a prepared Q-emuLator run until its drive holds the end marker e, then stops the emulator.
$ErrorActionPreference = 'Stop'
$exe = 'C:\Program Files (x86)\Q-emuLator\QemuLator.exe'
$config = Join-Path $Run 'turbo.QCF'
$drive = Join-Path $Run 'drive'
if (Get-Process -Name QemuLator -ErrorAction SilentlyContinue) { throw 'Another Q-emuLator is running.' }
if (Test-Path -LiteralPath (Join-Path $drive 'e')) { throw 'Refusing to overwrite a finished run.' }
$process = Start-Process -FilePath $exe -ArgumentList ('"' + $config + '"') -WindowStyle Hidden -PassThru
$observed = Get-CimInstance Win32_Process -Filter ('ProcessId=' + $process.Id)
$started = Get-Date
try {
    while (-not (Test-Path -LiteralPath (Join-Path $drive 'e'))) {
        if (-not (Get-Process -Id $process.Id -ErrorAction SilentlyContinue)) { throw 'The emulator exited.' }
        if (((Get-Date) - $started).TotalMinutes -gt $TimeoutMinutes) { throw "No end marker after $TimeoutMinutes minutes." }
        Start-Sleep -Seconds 4
    }
    Start-Sleep -Seconds 3
    Get-ChildItem -LiteralPath $drive | Select-Object Name, Length, LastWriteTime | Format-Table -AutoSize | Out-String
}
finally {
    $now = Get-CimInstance Win32_Process -Filter ('ProcessId=' + $process.Id)
    if ($now -and $now.ExecutablePath -eq $exe -and $now.CreationDate.ToUniversalTime() -eq $observed.CreationDate.ToUniversalTime()) { Stop-Process -Id $process.Id }
}
