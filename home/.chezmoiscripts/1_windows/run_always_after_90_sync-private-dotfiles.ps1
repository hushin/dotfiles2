# ~/ghq/github.com/hushin/private-dotfiles/home 配下の個人用ファイルを ~ にシンボリックリンクで同期する。
$repoHome = Join-Path $env:USERPROFILE "ghq\github.com\hushin\private-dotfiles\home"
$cmd = Join-Path $env:USERPROFILE "bin-win\sync-private-dotfiles.cmd"

if ((Test-Path -LiteralPath $repoHome -PathType Container) -and (Test-Path -LiteralPath $cmd -PathType Leaf)) {
    & $cmd
}
