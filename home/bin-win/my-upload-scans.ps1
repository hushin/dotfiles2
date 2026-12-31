# my-upload-scans.ps1
# ScanSnap Home が保存した PDF を Google Drive の所定フォルダへアップロードする
#
# 設計方針:
# - アップロード済み判定は「ファイル内容の MD5」で行う。何度実行しても重複しない
# - 送信後に Drive 側の md5Checksum と突き合わせ、破損や取り違えを検出する
# - アップロードに成功したファイルは既定で退避フォルダへ移動する (-NoPrune で抑止)
#   削除はしない。ScanSnap Home のフォルダは同アプリが管理しているため、
#   外から消すとライブラリ側に実体のない項目が残る。退避先から手動で判断する
# - 実行ログを ~/.logs/scan-upload/ に残す
#
# 使い方:
#   my-upload-scans.ps1 -DryRun          # 対象と保存先を表示するだけ
#   my-upload-scans.ps1                  # アップロードする
#   my-upload-scans.ps1 -Source doc      # doc フォルダのみ対象
#   my-upload-scans.ps1 -NoPrune          # アップロードのみ (ローカルに残す)
#   my-upload-scans.ps1 -Force           # 台帳を無視して再アップロード
#
# 前提:
#   gws auth login -s drive 済みであること
#
# 保存先:
#   <DriveFolderId>/<年>/<元のファイル名>
#   年はファイル名先頭の西暦4桁を優先し、無ければ実行時の年を使う

param(
    [switch]$DryRun,
    [switch]$NoPrune,
    [switch]$Force,
    [string[]]$Source = @(),
    [int]$MinAgeMinutes = 1
)

# Windows PowerShell 5.1 はネイティブコマンドへ渡す非ASCII引数を壊すため、
# pwsh 7 が使えるなら自身を pwsh で再実行する
if ($PSVersionTable.PSVersion.Major -lt 6) {
    $pwsh = Get-Command pwsh.exe -ErrorAction SilentlyContinue
    if (-not $pwsh) {
        Write-Error "pwsh (PowerShell 7) が必要です。winget install Microsoft.PowerShell で導入してください。"
        exit 1
    }
    & $pwsh.Source -NoProfile -ExecutionPolicy Bypass -File $PSCommandPath @PSBoundParameters
    exit $LASTEXITCODE
}

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Continue'

# ---------------------------------------------------------------------------
# 設定
# ---------------------------------------------------------------------------

$ScanSnapHomeRoot = Join-Path $env:APPDATA 'PFU\ScanSnap Home\ScanSnap Home'

# Label         : ログと台帳での識別子
# Paths         : アップロード元フォルダ一覧 (直下の PDF のみ対象、サブフォルダは辿らない)
# DriveFolderId : アップロード先 Google Drive フォルダ ID
# ルート直下の PDF は既定で doc 行き。
# レシート/名刺 は送り先が未定なので既定で無効。設定したら Enabled を $true にする
$Sources = @(
    @{
        Label         = 'doc'
        Paths         = @(
            $ScanSnapHomeRoot
            (Join-Path $ScanSnapHomeRoot 'doc')
        )
        DriveFolderId = '1hvj4Qg3CfkYzWOM1vPIE9L4SNCEN4mmD'
        Enabled       = $true
    }
    @{
        Label         = 'manual'
        Paths         = @((Join-Path $ScanSnapHomeRoot 'manual'))
        DriveFolderId = '1fgXIsNV_9IMAOsk4NapyvOWBwXTKPaxY'
        Enabled       = $true
    }
    @{
        Label         = 'meishi'
        Paths         = @((Join-Path $ScanSnapHomeRoot '名刺'))
        DriveFolderId = ''
        Enabled       = $false
    }
    @{
        Label         = 'receipt'
        Paths         = @((Join-Path $ScanSnapHomeRoot 'レシート'))
        DriveFolderId = ''
        Enabled       = $false
    }
)

$StateDir = Join-Path $env:LOCALAPPDATA 'scan-upload'
$LedgerPath = Join-Path $StateDir 'ledger.json'
$PruneRoot = Join-Path $StateDir 'pruned'
$LogPath = Join-Path $env:USERPROFILE '.logs\scan-upload'
$LogFile = Join-Path $LogPath "upload-$(Get-Date -Format 'yyyy-MM-dd').log"

# 既定で退避まで行う。-NoPrune 指定時のみアップロードに留める
$Prune = -not $NoPrune

# ---------------------------------------------------------------------------
# ユーティリティ
# ---------------------------------------------------------------------------

function Write-Log {
    param([string]$Message)
    $line = "[$(Get-Date -Format 'yyyy-MM-dd HH:mm:ss')] $Message"
    Write-Host $line
    Add-Content -Path $LogFile -Value $line -Encoding utf8
}

# JSON を全て ASCII へエスケープする。
# gws は引数を UTF-8 として受け取るが、呼び出し元のコードページ次第で
# 壊れることがあるため、非ASCII を \uXXXX に落として事故を防ぐ
function ConvertTo-AsciiJson {
    param([string]$Json)
    $sb = New-Object System.Text.StringBuilder
    foreach ($ch in $Json.ToCharArray()) {
        $c = [int]$ch
        if ($c -gt 126 -or $c -lt 32) {
            [void]$sb.Append('\u' + $c.ToString('x4'))
        } else {
            [void]$sb.Append($ch)
        }
    }
    return $sb.ToString()
}

# gws を呼び出し、終了コードと標準出力を返す。
# gws は "Using keyring backend: keyring" を stderr に出すので捨てる
function Invoke-Gws {
    param([string[]]$Arguments)

    $stdout = & gws @Arguments 2>$null
    $code = $LASTEXITCODE
    $text = if ($null -eq $stdout) { '' } else { (@($stdout) | Out-String).Trim() }

    return [pscustomobject]@{
        ExitCode = $code
        Stdout   = $text
    }
}

function Invoke-GwsJson {
    param([string[]]$Arguments)

    $r = Invoke-Gws -Arguments $Arguments

    if ($r.ExitCode -eq 2) {
        throw "Google の認証に失敗しました。'gws auth login -s drive' を実行してください。`n$($r.Stdout)"
    }
    if ($r.ExitCode -ne 0) {
        throw "gws が失敗しました (exit=$($r.ExitCode))`n$($r.Stdout)"
    }
    if ([string]::IsNullOrWhiteSpace($r.Stdout)) { return $null }

    return ($r.Stdout | ConvertFrom-Json)
}

# ファイル名先頭の西暦4桁を年として使う。無ければ現在年
function Get-ScanYear {
    param([System.IO.FileInfo]$File, [int]$Fallback)

    if ($File.Name -match '^(\d{4})') {
        $y = [int]$Matches[1]
        if ($y -ge 1900 -and $y -le 2200) { return $y }
    }
    return $Fallback
}

function Get-FileMd5 {
    param([string]$Path)
    return (Get-FileHash -Path $Path -Algorithm MD5).Hash.ToLower()
}

# アップロード済みファイルを退避フォルダへ移動する (削除はしない)
function Move-ToPrune {
    param(
        [System.IO.FileInfo]$File,
        [string]$Label,
        [int]$Year
    )

    $destDir = Join-Path (Join-Path $PruneRoot $Label) "$Year"
    if (-not (Test-Path $destDir)) {
        New-Item -ItemType Directory -Path $destDir -Force | Out-Null
    }

    $dest = Join-Path $destDir $File.Name
    if (Test-Path $dest) {
        $stamp = Get-Date -Format 'yyyyMMddHHmmss'
        $dest = Join-Path $destDir ("{0}_{1}{2}" -f $File.BaseName, $stamp, $File.Extension)
    }

    try {
        Move-Item -Path $File.FullName -Destination $dest -ErrorAction Stop
        Write-Log "MOVE: $($File.Name) -> $dest"
        return 1
    } catch {
        Write-Log "WARNING: 退避に失敗: $($File.Name) : $($_.Exception.Message)"
        return 0
    }
}

# ---------------------------------------------------------------------------
# 台帳
# ---------------------------------------------------------------------------

function New-Ledger {
    return [pscustomobject]@{
        version = 1
        files   = @{}
        folders = @{}
    }
}

function Read-Ledger {
    if (-not (Test-Path $LedgerPath)) { return (New-Ledger) }

    $raw = Get-Content -Path $LedgerPath -Raw -Encoding utf8
    if ([string]::IsNullOrWhiteSpace($raw)) { return (New-Ledger) }

    $ledger = New-Ledger
    try {
        $obj = $raw | ConvertFrom-Json
    } catch {
        Write-Log "WARNING: 台帳を読めませんでした。新規作成します: $($_.Exception.Message)"
        return $ledger
    }

    # JSON 由来のプロパティは PSCustomObject なので、扱いやすい Hashtable へ移す
    if (@($obj.PSObject.Properties).Count -gt 0 -and $obj.PSObject.Properties.Name -contains 'files') {
        foreach ($p in @($obj.files.PSObject.Properties)) {
            $ledger.files[$p.Name] = $p.Value
        }
    }
    if (@($obj.PSObject.Properties).Count -gt 0 -and $obj.PSObject.Properties.Name -contains 'folders') {
        foreach ($p in @($obj.folders.PSObject.Properties)) {
            $ledger.folders[$p.Name] = $p.Value
        }
    }
    return $ledger
}

function Save-Ledger {
    param($Ledger)
    if (-not (Test-Path $StateDir)) {
        New-Item -ItemType Directory -Path $StateDir -Force | Out-Null
    }
    $json = $Ledger | ConvertTo-Json -Depth 10
    # 書き込み途中で落ちても台帳が壊れないよう、一時ファイル経由で置き換える
    $tmp = "$LedgerPath.tmp"
    Set-Content -Path $tmp -Value $json -Encoding utf8
    Move-Item -Path $tmp -Destination $LedgerPath -Force
}

# 台帳は Hashtable。存在しないキー参照で StrictMode に引っかからないよう
# 必ず ContainsKey で判定してから取り出す
function Test-LedgerHasKey {
    param($Table, [string]$Key)
    return ($Table.ContainsKey($Key))
}

function Add-LedgerEntry {
    param($Table, [string]$Key, $Value)
    $Table[$Key] = $Value
}

# ---------------------------------------------------------------------------
# Drive
# ---------------------------------------------------------------------------

# 親フォルダ直下の指定名フォルダを取得し、無ければ作成する
function Get-OrCreateDriveFolder {
    param(
        [string]$ParentId,
        [string]$Name,
        $Ledger
    )

    $cacheKey = "$ParentId/$Name"
    if (Test-LedgerHasKey -Table $Ledger.folders -Key $cacheKey) {
        return $Ledger.folders[$cacheKey]
    }

    $q = "name='$Name' and mimeType='application/vnd.google-apps.folder' and trashed=false and '$ParentId' in parents"
    $listParams = ConvertTo-AsciiJson (@{
        q                         = $q
        fields                    = 'files(id,name)'
        supportsAllDrives         = $true
        includeItemsFromAllDrives = $true
    } | ConvertTo-Json -Compress)

    $res = Invoke-GwsJson @('drive', 'files', 'list', '--params', $listParams)
    $found = @()
    if ($res -and $res.PSObject.Properties.Name -contains 'files') { $found = @($res.files) }

    if ($found.Count -gt 0) {
        $id = $found[0].id
        Add-LedgerEntry -Table $Ledger.folders -Key $cacheKey -Value $id
        return $id
    }

    $createParams = ConvertTo-AsciiJson (@{
        supportsAllDrives = $true
        fields            = 'id,name'
    } | ConvertTo-Json -Compress)

    $meta = ConvertTo-AsciiJson (@{
        name     = $Name
        mimeType = 'application/vnd.google-apps.folder'
        parents  = @($ParentId)
    } | ConvertTo-Json -Compress)

    $created = Invoke-GwsJson @('drive', 'files', 'create', '--params', $createParams, '--json', $meta)
    if (-not $created -or -not $created.id) {
        throw "フォルダ '$Name' を作成できませんでした"
    }

    Add-LedgerEntry -Table $Ledger.folders -Key $cacheKey -Value $created.id
    Write-Log "フォルダ作成: $Name ($($created.id))"
    return $created.id
}

function Send-ToDrive {
    param(
        [System.IO.FileInfo]$File,
        [string]$ParentId,
        [string]$Md5,
        [string]$SourceLabel
    )

    $meta = ConvertTo-AsciiJson ([ordered]@{
        name          = $File.Name
        parents       = @($ParentId)
        appProperties = [ordered]@{ md5 = $Md5; source = $SourceLabel }
    } | ConvertTo-Json -Compress -Depth 5)

    $params = ConvertTo-AsciiJson (@{
        supportsAllDrives = $true
        fields            = 'id,name,size,md5Checksum,webViewLink'
    } | ConvertTo-Json -Compress)

    # gws はパストラバーサル対策で --upload の対象をカレントディレクトリ配下に
    # 制限しているため、ファイルの親フォルダへ移動して相対パスで渡す
    Push-Location -LiteralPath $File.DirectoryName
    try {
        $res = Invoke-GwsJson @(
            'drive', 'files', 'create',
            '--params', $params,
            '--json', $meta,
            '--upload', ".\$($File.Name)",
            '--upload-content-type', 'application/pdf'
        )
    } finally {
        Pop-Location
    }

    if (-not $res -or -not $res.id) {
        throw "アップロード結果に id がありません"
    }

    # 取り違え・破損の検出: Drive 側のハッシュかサイズを突き合わせる
    $hasMd5 = $res.PSObject.Properties.Name -contains 'md5Checksum'
    if ($hasMd5 -and $res.md5Checksum) {
        if ($res.md5Checksum.ToLower() -ne $Md5) {
            throw "ハッシュ不一致 (local=$Md5 drive=$($res.md5Checksum))"
        }
    } elseif ($res.PSObject.Properties.Name -contains 'size' -and $res.size) {
        if ([long]$res.size -ne [long]$File.Length) {
            throw "サイズ不一致 (local=$($File.Length) drive=$($res.size))"
        }
    }

    return $res
}

# ---------------------------------------------------------------------------
# メイン
# ---------------------------------------------------------------------------

foreach ($dir in @($LogPath, $StateDir)) {
    if (-not (Test-Path $dir)) {
        New-Item -ItemType Directory -Path $dir -Force | Out-Null
    }
}

if ($DryRun) {
    Write-Log "=== スキャンPDFのDriveアップロード (ドライラン: 実際には送信しません) ==="
} else {
    Write-Log "=== スキャンPDFのDriveアップロード開始 ==="
}

if ($Prune) {
    Write-Log "NOTE: 成功したファイルは退避フォルダへ移動します (-NoPrune で抑止)。"
    Write-Log "      ScanSnap Home が管理しているファイルを動かすと、ライブラリ側に"
    Write-Log "      実体のない項目が残ります。退避先: $PruneRoot"
}

$requested = @($Source)
$targets = @($Sources | Where-Object {
    $_.Enabled -and ($requested.Count -eq 0 -or $requested -contains $_.Label)
})

foreach ($u in $requested) {
    $known = @($Sources | Where-Object { $_.Label -eq $u })
    if ($known.Count -eq 0) {
        Write-Log "WARNING: 未知のソース名を無視します: $u"
    }
}
if ($targets.Count -eq 0) {
    Write-Log "ERROR: 対象ソースがありません"
    exit 1
}

$ledger = Read-Ledger
$now = Get-Date
$currentYear = $now.Year

$uploaded = 0
$skipped = 0
$prunedCount = 0
$failed = 0

foreach ($src in $targets) {
    if ([string]::IsNullOrWhiteSpace($src.DriveFolderId)) {
        Write-Log "--- [$($src.Label)]"
        Write-Log "WARNING: DriveFolderId が未設定のためスキップします"
        continue
    }

    foreach ($srcPath in @($src.Paths)) {
        Write-Log "--- [$($src.Label)] $srcPath"

        if (-not (Test-Path -LiteralPath $srcPath)) {
            Write-Log "WARNING: フォルダが見つかりません: $srcPath"
            continue
        }

        $files = @(Get-ChildItem -LiteralPath $srcPath -File -Filter *.pdf | Sort-Object Name)
        if ($files.Count -eq 0) {
            Write-Log "PDF なし"
            continue
        }

        foreach ($file in $files) {
            $ageMin = ($now - $file.LastWriteTime).TotalMinutes
            if ($ageMin -lt $MinAgeMinutes) {
                Write-Log "SKIP (書き込み直後のため保留): $($file.Name)"
                $skipped++
                continue
            }

            try {
                $md5 = Get-FileMd5 -Path $file.FullName
            } catch {
                Write-Log "ERROR: ハッシュ計算に失敗: $($file.Name) : $($_.Exception.Message)"
                $failed++
                continue
            }

            $ledgerKey = "$($src.Label):$md5"

            if ((Test-LedgerHasKey -Table $ledger.files -Key $ledgerKey) -and -not $Force) {
                $entry = $ledger.files[$ledgerKey]
                Write-Log "SKIP (アップロード済み $($entry.uploadedAt)): $($file.Name)"
                $skipped++
                if ($Prune) {
                    if ($DryRun) {
                        Write-Log "DRYRUN move (退避): $($file.Name)"
                    } else {
                        $prunedCount += (Move-ToPrune -File $file -Label $src.Label -Year ([int]$entry.year))
                    }
                }
                continue
            }

            $year = Get-ScanYear -File $file -Fallback $currentYear
            $destName = "$($src.Label) / $year / $($file.Name)"

            if ($DryRun) {
                $kb = [math]::Round($file.Length / 1KB, 1)
                Write-Log "DRYRUN upload: $($file.Name) [${kb} KB] -> $destName"
                $uploaded++
                continue
            }

            try {
                $yearFolderId = Get-OrCreateDriveFolder -ParentId $src.DriveFolderId -Name "$year" -Ledger $ledger
                $res = Send-ToDrive -File $file -ParentId $yearFolderId -Md5 $md5 -SourceLabel $src.Label

                Add-LedgerEntry -Table $ledger.files -Key $ledgerKey -Value ([ordered]@{
                    name       = $file.Name
                    source     = $src.Label
                    year       = $year
                    driveId    = $res.id
                    drivePath  = $destName
                    size       = $file.Length
                    uploadedAt = (Get-Date -Format 'yyyy-MM-dd HH:mm:ss')
                })
                Save-Ledger -Ledger $ledger

                Write-Log "OK  : $($file.Name) -> $destName"
                $uploaded++

                if ($Prune) {
                    $prunedCount += (Move-ToPrune -File $file -Label $src.Label -Year $year)
                }
            } catch {
                Write-Log "ERROR: $($file.Name) : $($_.Exception.Message)"
                $failed++
            }
        }
    }
}

Save-Ledger -Ledger $ledger

Write-Log "=== 完了: アップロード $uploaded / スキップ $skipped / 退避 $prunedCount / 失敗 $failed ==="

if ($failed -gt 0) { exit 1 }
exit 0
