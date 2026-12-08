# Windows Wi-Fi 安定化設定スクリプト（TP-Link Wi-Fi 7 PCIe / MediaTek MT7925 向け）
# - 切断・スリープ復帰後の約1分オフライン対策（省電力 / 802.11be / ローミング / WOWLAN / PCIe ASPM）
# Usage:
#   my-setup.ps1 setup-wifi-stability
#   ~\bin-win\setup-scripts\setup-wifi-stability.ps1 [-AdapterName 'Wi-Fi'] [-Force] [-ShowCurrent]

param(
    [string]$AdapterName = 'Wi-Fi',
    [switch]$Force,
    [switch]$ShowCurrent
)

$ErrorActionPreference = 'Stop'

# 適用するアダプター詳細設定（RegistryKeyword は日本語環境での文字化け回避のため ASCII 指定）
$AdapterSettings = @(
    @{ Keyword = 'LowPowerEnable';      Value = 0; Label = 'Power Saving -> 無効' }
    @{ Keyword = 'CurrPhyMode';         Value = 1; Label = '802.11be/ax/ac/n/abg -> 2. 802.11ax' }
    @{ Keyword = 'RoamNeedIndicateTh';  Value = 0; Label = 'ローミングの積極性 -> 1. 無効' }
    @{ Keyword = 'PreferredBand';       Value = 2; Label = '優先バンド -> 3. 5 GHz バンドを優先' }
    @{ Keyword = '*WakeOnMagicPacket';  Value = 0; Label = 'Wake on Magic Packet -> 無効' }
    @{ Keyword = 'WakeOnPattern';       Value = 0; Label = 'Wake on Pattern Match -> 無効' }
    @{ Keyword = 'PMARPOffload';        Value = 0; Label = 'ARP Offload for WOWLAN -> 無効' }
    @{ Keyword = 'PMNSOffload';         Value = 0; Label = 'NS Offload for WOWLAN -> 無効' }
    @{ Keyword = 'PMWiFiRekeyOffload';  Value = 0; Label = 'GTK Rekey for WOWLAN -> 無効' }
)

function Show-CurrentState {
    param([string]$Name)

    $keywords = $AdapterSettings | ForEach-Object { $_.Keyword }
    Write-Host "=== 現在の Wi-Fi アダプター設定 ($Name) ===" -ForegroundColor Cyan
    Get-NetAdapterAdvancedProperty -Name $Name -ErrorAction Stop |
        Where-Object { $_.RegistryKeyword -in $keywords } |
        Select-Object DisplayName, DisplayValue, RegistryKeyword, @{ N = 'RegistryValue'; E = { $_.RegistryValue -join ',' } } |
        Format-Table -AutoSize

    Write-Host "=== 現在の PCI Express リンク状態電源管理 (ASPM) ===" -ForegroundColor Cyan
    powercfg /q SCHEME_CURRENT SUB_PCIEXPRESS ASPM | Select-String -Pattern '電源設定の GUID|現在の AC|現在の DC|フレンドリ名'
}

if ($ShowCurrent) {
    Show-CurrentState -Name $AdapterName
    exit 0
}

# 管理者権限へ自動昇格
$isAdmin = ([Security.Principal.WindowsPrincipal] [Security.Principal.WindowsIdentity]::GetCurrent()).IsInRole(
    [Security.Principal.WindowsBuiltInRole]::Administrator
)
if (-not $isAdmin) {
    $argList = @('-NoExit', '-File', "`"$($MyInvocation.MyCommand.Path)`"", '-AdapterName', "`"$AdapterName`"")
    if ($Force) { $argList += '-Force' }
    Start-Process -Wait -FilePath 'PowerShell.exe' -Verb RunAs -ArgumentList ($argList -join ' ')
    exit 0
}

$adapter = Get-NetAdapter -Name $AdapterName -ErrorAction SilentlyContinue
if (-not $adapter) {
    Write-Error "Wi-Fi アダプター '$AdapterName' が見つかりません。Get-NetAdapter で名前を確認して -AdapterName で指定してください。"
    exit 1
}

Write-Host "Wi-Fi 安定化設定を適用します（対象: $($adapter.Name) / $($adapter.InterfaceDescription)）" -ForegroundColor Green
Write-Host ""
Write-Host "適用内容:" -ForegroundColor Cyan
foreach ($item in $AdapterSettings) {
    Write-Host "  - $($item.Label) ($($item.Keyword)=$($item.Value))" -ForegroundColor White
}
Write-Host "  - PCI Express リンク状態の電源管理 (AC) -> オフ (ASPM=0)" -ForegroundColor White
Write-Host ""
Write-Host "※設定変更があった場合、Wi-Fi が数秒間だけ再接続されます。" -ForegroundColor Yellow

if (-not $Force) {
    Write-Host "実行しますか？ (y/N): " -NoNewline -ForegroundColor Yellow
    $confirmation = Read-Host
    if ($confirmation -ne 'y' -and $confirmation -ne 'Y') {
        Write-Host "キャンセルしました。" -ForegroundColor Red
        exit 0
    }
}

try {
    $existingProps = @{}
    foreach ($prop in (Get-NetAdapterAdvancedProperty -Name $AdapterName -ErrorAction Stop)) {
        if ($prop.RegistryKeyword) {
            $existingProps[$prop.RegistryKeyword] = $prop
        }
    }

    $changedCount = 0
    foreach ($item in $AdapterSettings) {
        $kw = $item.Keyword
        if (-not $existingProps.ContainsKey($kw)) {
            Write-Host "[SKIP] 未対応プロパティ: $kw ($($item.Label))" -ForegroundColor Yellow
            continue
        }

        $current = ($existingProps[$kw].RegistryValue | Select-Object -First 1)
        if ("$current" -eq "$($item.Value)") {
            Write-Host "[OK]   変更なし: $($item.Label)" -ForegroundColor Gray
            continue
        }

        Set-NetAdapterAdvancedProperty -Name $AdapterName -RegistryKeyword $kw -RegistryValue $item.Value -NoRestart -ErrorAction Stop
        Write-Host "[SET]  適用済み: $($item.Label)" -ForegroundColor Green
        $changedCount++
    }

    if ($changedCount -gt 0) {
        Write-Host "アダプターを再起動して変更を反映します..." -ForegroundColor Cyan
        Restart-NetAdapter -Name $AdapterName -ErrorAction Stop
    }

    # PCI Express リンク状態の電源管理 (ASPM / AC電源) をオフ
    powercfg /setacvalueindex SCHEME_CURRENT SUB_PCIEXPRESS ASPM 0 | Out-Null
    powercfg /setactive SCHEME_CURRENT | Out-Null
    Write-Host "[SET]  PCI Express リンク状態の電源管理 (AC) = オフ" -ForegroundColor Green

    Write-Host ""
    Show-CurrentState -Name $AdapterName
    Write-Host "完了しました。" -ForegroundColor Green
}
catch {
    Write-Error "エラーが発生しました: $($_.Exception.Message)"
    exit 1
}
