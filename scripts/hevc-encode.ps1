# hevc-encode for native Windows (Windows PowerShell 5.1), for long encodes
# that must survive WSL stopping (a WSL update shuts the VM down).
# The same encode as the sh script `hevc-encode` beside this one, which holds
# the reasons for the settings: change the ffmpeg options in both.
# It runs at Idle priority (like nice 19), keeps Windows from sleeping when idle
# (closing the lid, Sleep and restarts still stop it) and shows percent and ETA.
# Installed by copying this file and hevc-encode.cmd to %USERPROFILE%\bin.
# Usage: hevc-encode [-n] [-S] IN.mkv [OUT.mkv] [-- EXTRA FFMPEG OPTIONS]
#   OUT defaults to IN with _HEVC before the extension; -n prints the command;
#   -S leaves out the input's subtitles.
#   Extra options go before OUT, e.g. `-- -t 60` for a one-minute test clip
#   (from PowerShell quote the separator: '--').
$ErrorActionPreference = 'Stop'

function Fail($message, $code) {
    [Console]::Error.WriteLine("hevc-encode: $message")
    exit $code
}

$rest = @($args | ForEach-Object { "$_" })
$i = 0
$dry = $false
$subs = @('-c:s', 'copy')
while ($i -lt $rest.Count) {
    if ($rest[$i] -ceq '-n') { $dry = $true }
    elseif ($rest[$i] -ceq '-S') { $subs = @('-map', '-0:s') }
    else { break }
    $i++
}
if ($i -ge $rest.Count) {
    Fail 'usage: hevc-encode [-n] [-S] IN.mkv [OUT.mkv] [-- EXTRA FFMPEG OPTIONS]' 2
}
$in = $rest[$i]; $i++
$out = $null
if ($i -lt $rest.Count -and $rest[$i] -ne '--' -and -not $rest[$i].StartsWith('-')) {
    $out = $rest[$i]; $i++
}
if ($i -lt $rest.Count -and $rest[$i] -eq '--') { $i++ }
$extra = @()
if ($i -lt $rest.Count) { $extra = @($rest[$i..($rest.Count - 1)]) }

if (-not (Test-Path -LiteralPath $in -PathType Leaf)) { Fail "$in not found" 1 }
if (-not $out) {
    $ext = [IO.Path]::GetExtension($in)
    $out = $in.Substring(0, $in.Length - $ext.Length) + '_HEVC.mkv'
}
if (Test-Path -LiteralPath $out) { Fail "$out exists" 1 }

# libopus refuses 5.1(side): relabel it in every audio track that has it.
$af = @()
$n = 0
$layouts = @(& ffprobe -v error -select_streams a -show_entries stream=channel_layout -of csv=p=0 $in)
if ($LASTEXITCODE -ne 0) { Fail "ffprobe failed on $in" 1 }
foreach ($layout in $layouts) {
    if ($layout -eq '5.1(side)') { $af += "-filter:a:$n", 'channelmap=channel_layout=5.1' }
    if ($layout -eq '5.0(side)') { $af += "-filter:a:$n", 'channelmap=channel_layout=5.0' }
    $n++
}

$ff = @('-hide_banner', '-nostdin', '-i', $in, '-map', '0',
    '-c:v', 'libx265', '-pix_fmt', 'yuv420p10le', '-preset', 'slow', '-crf', '18',
    '-x265-params', 'no-sao=1:aq-mode=3:psy-rd=2.0:psy-rdoq=1.0:log-level=error') +
    $af + @('-c:a', 'libopus', '-b:a', '384k', '-mapping_family', '1') + $subs + $extra + @($out)
if ($dry) { "ffmpeg $ff"; exit 0 }

$total = [double](& ffprobe -v error -show_entries format=duration -of csv=p=0 $in)
$t = [array]::IndexOf($extra, '-t')
$limit = 0.0
if ($t -ge 0 -and [double]::TryParse($extra[$t + 1], [ref]$limit)) { $total = [Math]::Min($total, $limit) }

Add-Type -Name P -Namespace KeepAwake -MemberDefinition '[DllImport("kernel32.dll")] public static extern uint SetThreadExecutionState(uint f);'
$process = [Diagnostics.Process]::GetCurrentProcess()
$priority = $process.PriorityClass
$status = 1
try {
    # ES_CONTINUOUS|ES_SYSTEM_REQUIRED
    if ([KeepAwake.P]::SetThreadExecutionState([uint32]'0x80000001') -eq 0) {
        [Console]::Error.WriteLine('hevc-encode: cannot block sleep, going on')
    }
    $process.PriorityClass = 'Idle' # ffmpeg inherits it
    $clock = [Diagnostics.Stopwatch]::StartNew()
    $fps = ''
    $done = 0.0
    & ffmpeg -nostats -progress pipe:1 @ff | ForEach-Object {
        $key, $value = $_ -split '=', 2
        if ($key -eq 'fps') { $fps = $value }
        elseif ($key -eq 'out_time_us' -and $value -match '^\d+$') { $done = [double]$value / 1e6 }
        elseif ($key -eq 'progress' -and $total -gt 0) {
            $line = '{0,5:F1}%  {1} fps  elapsed {2:d\.hh\:mm\:ss}' -f (100 * $done / $total), $fps, $clock.Elapsed
            if ($done -gt 0) {
                $left = [TimeSpan]::FromSeconds([Math]::Max(0, $clock.Elapsed.TotalSeconds * ($total - $done) / $done))
                $line += '  ETA {0:d\.hh\:mm\:ss} ({1:ddd HH:mm})' -f $left, (Get-Date).Add($left)
            }
            Write-Host -NoNewline "`r$line   "
        }
    }
    $status = $LASTEXITCODE
    Write-Host ''
}
finally {
    $process.PriorityClass = $priority
    [KeepAwake.P]::SetThreadExecutionState([uint32]'0x80000000') | Out-Null
}
exit $status
