# pwsh 7 から chezmoi を実行すると PSModulePath が継承され、Windows PowerShell 5.1 で
# Microsoft.PowerShell.Utility が 7.x 側で解決されて標準コマンドレットが壊れるため初期化する
if ($PSVersionTable.PSEdition -eq "Desktop") {
    $env:PSModulePath = "$env:USERPROFILE\Documents\WindowsPowerShell\Modules;" +
        [System.Environment]::GetEnvironmentVariable("PSModulePath", "Machine")
    Remove-Module Microsoft.PowerShell.Utility -Force -ErrorAction SilentlyContinue
    Import-Module Microsoft.PowerShell.Utility
}

$env:Path = [System.Environment]::GetEnvironmentVariable("Path", "Machine") + ";" +
    [System.Environment]::GetEnvironmentVariable("Path", "User")

if (-not (Get-Command hc -ErrorAction SilentlyContinue)) {
    Write-Host "herdr-core (hc) が見つからないため WSL マシン登録をスキップします。" -ForegroundColor Yellow
    exit 0
}

if (-not (Get-Command wsl.exe -ErrorAction SilentlyContinue)) {
    Write-Host "wsl.exe が見つからないため WSL マシン登録をスキップします。" -ForegroundColor Yellow
    exit 0
}

$distro = "Ubuntu"
$machineName = "wsl"

$prevWslUtf8 = $env:WSL_UTF8
$env:WSL_UTF8 = "1"
try {
    $distros = @(wsl.exe -l -q 2>$null | ForEach-Object { ($_ -replace "`0", "").Trim() } | Where-Object { $_ })
} finally {
    if ($null -eq $prevWslUtf8) {
        Remove-Item Env:WSL_UTF8 -ErrorAction SilentlyContinue
    } else {
        $env:WSL_UTF8 = $prevWslUtf8
    }
}

if (-not ($distros -contains $distro)) {
    Write-Host "WSL ディストリビューション '$distro' が見つからないためスキップします。" -ForegroundColor Yellow
    exit 0
}

$machinesJson = hc machine ls --json 2>$null
if ($LASTEXITCODE -eq 0 -and $machinesJson) {
    $existing = ($machinesJson | ConvertFrom-Json).machines | Where-Object { $_.name -eq $machineName }
    if ($existing) {
        Write-Host "herdr-core: マシン '$machineName' は既に登録されています。" -ForegroundColor Green
        exit 0
    }
}

# WSL 側に herdr-core が未導入なら先にインストールする
wsl.exe -d $distro -e sh -c 'test -x "$HOME/.local/bin/herdr-core"'
if ($LASTEXITCODE -ne 0) {
    Write-Host "WSL ($distro) に herdr-core をインストールします..." -ForegroundColor Yellow
    wsl.exe -d $distro -e sh -c 'curl -fsSL https://releases.herdr.dev/core/install.sh | sh'
    if ($LASTEXITCODE -ne 0) {
        throw "WSL ($distro) への herdr-core インストールに失敗しました。"
    }
}

Write-Host "herdr-core: WSL ($distro) をマシン '$machineName' として登録します..." -ForegroundColor Yellow
hc machine add --via "wsl.exe -d $distro -e sh -c" --name $machineName
if ($LASTEXITCODE -ne 0) {
    throw "herdr-core へのマシン '$machineName' 登録に失敗しました。"
}
Write-Host "herdr-core: マシン '$machineName' の登録が完了しました。" -ForegroundColor Green
