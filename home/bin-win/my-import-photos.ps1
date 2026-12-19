# my-import-photos.ps1
# SDカード(F:\DCIM)のRAW/JPEGとF:\PRIVATE\M4ROOT\CLIPのMP4を撮影日別フォルダに整理しつつ、
# PCローカルと外付けSSD(E:)の2箇所へ取り込む
# 取り込みが全件成功したら確認なしでSDカード側の元ファイルを削除し、SDカードを取り外す

$SdCardDrive = "F:"
$SdCardPath = "$SdCardDrive\DCIM"
$SdCardMoviePath = "$SdCardDrive\PRIVATE\M4ROOT\CLIP"
$PcDestRoot = "$env:USERPROFILE\Pictures\RAW"
$SsdDestRoot = "E:\Photos"
$LogPath = "$env:USERPROFILE\.logs\photo-import"
$LogFile = "$LogPath\import-$(Get-Date -Format 'yyyy-MM-dd').log"

function Write-Log {
    param([string]$Message)
    $Timestamp = Get-Date -Format 'yyyy-MM-dd HH:mm:ss'
    $LogEntry = "[$Timestamp] $Message"
    Write-Host $LogEntry
    $LogEntry | Out-File -FilePath $LogFile -Append -Encoding UTF8
}

function Invoke-DriveEject {
    param([string]$DriveLetter)

    $driveRoot = "$DriveLetter\"
    if (-not (Test-Path -LiteralPath $driveRoot)) {
        Write-Log "INFO: ドライブ $DriveLetter は既に取り外されています"
        return $true
    }

    if ((Get-Location).Path -like "$DriveLetter*") {
        Set-Location -Path $env:USERPROFILE
    }

    Write-Log "SDカード ($DriveLetter) を取り外しています..."
    $shell = $null
    try {
        $shell = New-Object -ComObject Shell.Application
        $driveItem = $shell.Namespace(17).ParseName($DriveLetter)
        if (-not $driveItem) {
            Write-Log "WARNING: Shell からドライブ $DriveLetter を取得できませんでした"
            return $false
        }

        $ejectVerb = $driveItem.Verbs() |
            Where-Object { $_.Name -match '取り出し|Eject' } |
            Select-Object -First 1
        if ($ejectVerb) {
            $ejectVerb.DoIt()
        } else {
            $driveItem.InvokeVerb("Eject")
        }

        # 非同期の取り外し完了を待機する（プロセス終了による中断を防ぐ）
        $timeoutSeconds = 10
        $elapsed = 0.0
        while ($elapsed -lt $timeoutSeconds) {
            Start-Sleep -Milliseconds 500
            $elapsed += 0.5
            if (-not (Test-Path -LiteralPath $driveRoot)) {
                Write-Log "SDカード ($DriveLetter) を安全に取り外しました"
                return $true
            }
        }

        Write-Log "WARNING: SDカード ($DriveLetter) の取り外し完了を確認できませんでした（他のアプリが使用中の可能性があります）"
        return $false
    } catch {
        Write-Log "ERROR: SDカード ($DriveLetter) の取り外しに失敗しました: $_"
        return $false
    } finally {
        if ($shell) {
            [void][System.Runtime.InteropServices.Marshal]::ReleaseComObject($shell)
        }
    }
}

if (-not (Test-Path $LogPath)) {
    New-Item -ItemType Directory -Path $LogPath -Force | Out-Null
}

Write-Log "=== 写真取り込み開始 ==="

if (-not (Test-Path $SdCardPath)) {
    Write-Log "ERROR: SDカードが見つかりません: $SdCardPath"
    exit 1
}

$SsdDrive = Split-Path -Path $SsdDestRoot -Qualifier
if ($SsdDrive -and -not (Test-Path -LiteralPath "$SsdDrive\")) {
    Write-Log "ERROR: 外付けSSDが見つかりません: $SsdDrive"
    exit 1
}

try {
    $null = & exiftool -ver 2>$null
} catch {
    Write-Log "ERROR: exiftoolが見つかりません。'winget install OliverBetz.ExifTool' でインストールしてください"
    exit 1
}

$SourcePaths = @($SdCardPath)
if (Test-Path $SdCardMoviePath) {
    $SourcePaths += $SdCardMoviePath
} else {
    Write-Log "WARNING: 動画フォルダが見つかりません: $SdCardMoviePath"
}

Write-Log "撮影日を取得中: $($SourcePaths -join ', ')"
$exifJson = & exiftool -r -j -DateTimeOriginal -d "%Y-%m-%d" @SourcePaths 2>$null
$exifData = if ($exifJson) { @($exifJson | ConvertFrom-Json) } else { @() }

if ($exifData.Count -eq 0) {
    Write-Log "WARNING: 取り込み対象のファイルが見つかりませんでした"
    exit 0
}

Write-Log "$($exifData.Count) 件のファイルを検出しました"

$copiedPc = 0
$skippedPc = 0
$copiedSsd = 0
$skippedSsd = 0
$failedCount = 0
$copiedBytes = 0
$totalCount = $exifData.Count
$index = 0
$copyStartTime = Get-Date
$importItems = New-Object System.Collections.Generic.List[object]

foreach ($entry in $exifData) {
    $index++
    $sourceFile = $entry.SourceFile
    $shotDate = $entry.DateTimeOriginal
    if (-not $shotDate) {
        $shotDate = (Get-Item -LiteralPath $sourceFile).LastWriteTime.ToString("yyyy-MM-dd")
    }
    $fileName = Split-Path $sourceFile -Leaf

    $pcDestDir = Join-Path $PcDestRoot $shotDate
    $ssdDestDir = Join-Path $SsdDestRoot $shotDate
    $pcDestFile = Join-Path $pcDestDir $fileName
    $ssdDestFile = Join-Path $ssdDestDir $fileName

    $importItems.Add([pscustomobject]@{
        SourceFile  = $sourceFile
        PcDestFile  = $pcDestFile
        SsdDestFile = $ssdDestFile
    })

    Write-Progress -Activity "写真取り込み中" -Status "$index / $totalCount : $fileName" -PercentComplete ([int](($index / $totalCount) * 100))

    try {
        if (-not (Test-Path -LiteralPath $pcDestDir)) { New-Item -ItemType Directory -Path $pcDestDir -Force -ErrorAction Stop | Out-Null }
        if (-not (Test-Path -LiteralPath $ssdDestDir)) { New-Item -ItemType Directory -Path $ssdDestDir -Force -ErrorAction Stop | Out-Null }

        if (Test-Path -LiteralPath $pcDestFile) {
            $skippedPc++
        } else {
            Copy-Item -LiteralPath $sourceFile -Destination $pcDestFile -Force -ErrorAction Stop
            $copiedPc++
            $copiedBytes += (Get-Item -LiteralPath $pcDestFile).Length
        }

        if (Test-Path -LiteralPath $ssdDestFile) {
            $skippedSsd++
        } else {
            # SDカードへの読み直しを避けるため、既にコピー済みならPC側からコピーする
            $copySource = if (Test-Path -LiteralPath $pcDestFile) { $pcDestFile } else { $sourceFile }
            Copy-Item -LiteralPath $copySource -Destination $ssdDestFile -Force -ErrorAction Stop
            $copiedSsd++
        }
    } catch {
        $failedCount++
        Write-Log "ERROR: 取り込みに失敗しました: $sourceFile ($_)"
    }

    if ($index % 20 -eq 0 -or $index -eq $totalCount) {
        $elapsed = (Get-Date) - $copyStartTime
        $mbPerSec = if ($elapsed.TotalSeconds -gt 0) { [math]::Round(($copiedBytes / 1MB) / $elapsed.TotalSeconds, 1) } else { 0 }
        Write-Log ("進捗: {0}/{1} 件 (経過 {2:mm\:ss}, 平均 {3} MB/s)" -f $index, $totalCount, $elapsed, $mbPerSec)
    }
}

Write-Progress -Activity "写真取り込み中" -Completed
Write-Log "PC ($PcDestRoot): $copiedPc 件コピー, $skippedPc 件スキップ (既存)"
Write-Log "SSD ($SsdDestRoot): $copiedSsd 件コピー, $skippedSsd 件スキップ (既存)"

if ($failedCount -gt 0) {
    Write-Log "ERROR: $failedCount 件の取り込みに失敗したため、SDカードの削除と取り外しを中止します"
    exit 1
}

Write-Log "=== 写真取り込み完了 ==="

$deletedCount = 0
$deleteSkipped = 0
$deleteFailed = 0
foreach ($item in $importItems) {
    $sourceFile = $item.SourceFile
    $pcDestFile = $item.PcDestFile
    $ssdDestFile = $item.SsdDestFile

    if ((Test-Path -LiteralPath $sourceFile) -and (Test-Path -LiteralPath $pcDestFile) -and (Test-Path -LiteralPath $ssdDestFile)) {
        $sourceSize = (Get-Item -LiteralPath $sourceFile).Length
        $pcSize = (Get-Item -LiteralPath $pcDestFile).Length
        $ssdSize = (Get-Item -LiteralPath $ssdDestFile).Length

        if ($sourceSize -eq $pcSize -and $sourceSize -eq $ssdSize) {
            try {
                Remove-Item -LiteralPath $sourceFile -Force -ErrorAction Stop
                $deletedCount++
            } catch {
                Write-Log "ERROR: SDカードからの削除に失敗しました: $sourceFile ($_)"
                $deleteFailed++
            }
        } else {
            Write-Log "WARNING: ファイルサイズが一致しないため削除をスキップ: $sourceFile (元:$sourceSize, PC:$pcSize, SSD:$ssdSize)"
            $deleteSkipped++
        }
    } else {
        Write-Log "WARNING: コピー先が確認できないため削除をスキップ: $sourceFile"
        $deleteSkipped++
    }
}
Write-Log "SDカードから $deletedCount 件削除しました ($deleteSkipped 件スキップ, $deleteFailed 件失敗)"

if ($deleteSkipped -gt 0 -or $deleteFailed -gt 0) {
    Write-Log "WARNING: SDカードに未削除のファイルが残っているため、取り外しをスキップします"
    exit 1
}

Start-Sleep -Milliseconds 500
if (-not (Invoke-DriveEject -DriveLetter $SdCardDrive)) {
    exit 1
}
