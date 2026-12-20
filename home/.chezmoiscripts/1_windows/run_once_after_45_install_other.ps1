# pwsh 7 から chezmoi を実行すると PSModulePath が継承され、Windows PowerShell 5.1 で
# Microsoft.PowerShell.Utility が 7.x 側で解決されて New-Guid 等が使えなくなるため初期化する
if ($PSVersionTable.PSEdition -eq "Desktop") {
    $env:PSModulePath = "$env:USERPROFILE\Documents\WindowsPowerShell\Modules;" +
        [System.Environment]::GetEnvironmentVariable("PSModulePath", "Machine")
    Remove-Module Microsoft.PowerShell.Utility -Force -ErrorAction SilentlyContinue
    Import-Module Microsoft.PowerShell.Utility
}

# Claude Code のインストール確認とインストール
if (-not (Get-Command claude -ErrorAction SilentlyContinue)) {
    Write-Host "Claude Code がインストールされていません。インストールを開始します..." -ForegroundColor Yellow
    irm https://claude.ai/install.ps1 | iex
    Write-Host "Claude Code のインストールが完了しました。" -ForegroundColor Green
} else {
    Write-Host "Claude Code は既にインストールされています。" -ForegroundColor Green
}

$env:Path = [System.Environment]::GetEnvironmentVariable("Path", "Machine") + ";" +
    [System.Environment]::GetEnvironmentVariable("Path", "User")

# Google Workspace CLI (gws)
if (-not (Get-Command gws -ErrorAction SilentlyContinue) -and (Get-Command npm -ErrorAction SilentlyContinue)) {
    Write-Host "Installing @googleworkspace/cli (gws)..." -ForegroundColor Yellow
    npm install -g --allow-scripts=@googleworkspace/cli @googleworkspace/cli
}

# research-sources (rsrc)
if (-not (Get-Command rsrc -ErrorAction SilentlyContinue) -and (Get-Command uv -ErrorAction SilentlyContinue)) {
    Write-Host "Installing research-sources (rsrc)..." -ForegroundColor Yellow
    uv tool install research-sources
}

# Gemini API CLI (gemini-api)
if (-not (Get-Command gemini-api -ErrorAction SilentlyContinue)) {
    Write-Host "Installing gemini-api CLI..." -ForegroundColor Yellow
    irm https://raw.githubusercontent.com/google-gemini/gemini-api-cli/main/scripts/install.ps1 | iex
}

# herdr-core (hc)
if (-not (Get-Command hc -ErrorAction SilentlyContinue)) {
    Write-Host "Installing herdr-core (hc)..." -ForegroundColor Yellow
    irm https://releases.herdr.dev/core/install.ps1 | iex
}
