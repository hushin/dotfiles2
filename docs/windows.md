# Windows セットアップ

## セットアップ script

個人用のセットアップ script を選択して実行

```powershell
my-setup.ps1
```

### キーボード レジストリのキーリマップ

- `change-hhk-key`: HHK US キーボードを変更
- `change-jis-key`: JIS キーボードを変更

実行後再起動して反映

### 各種アプリインストール

`install-0-all`

### Wi-Fi 安定化設定（MediaTek MT7925 / TP-Link Wi-Fi 7 PCIe 向け）

切断および S3 スリープ復帰後のオフライン対策として、Wi-Fi アダプター詳細設定（省電力・802.11be・ローミング・WOWLAN 5 項目）と PCIe ASPM（AC 電源）をまとめて調整します（管理者権限へ自動昇格）。

```powershell
my-setup.ps1 setup-wifi-stability

# 現在値だけ確認（管理者権限不要）
~\bin-win\setup-scripts\setup-wifi-stability.ps1 -ShowCurrent
```

### プロジェクトバックアップ (restic)

`setup-project-backup` は restic のパスワードを 1Password から取得します。バックアップ実行時は DPAPI で暗号化したキャッシュを使うため、1Password の認証ダイアログは表示されません。

```powershell
# 1Password に Password アイテムがなければ、確認のうえ自動生成して作成する
my-setup.ps1 setup-project-backup

# 別の vault / item を使う場合は setup script を直接実行する
~\bin-win\setup-scripts\setup-project-backup.ps1 -OpVault "Personal" -OpItem "restic-backup"
```

- vault 名を省略すると 1Password の vault を自動選択します（1 つだけなら自動、複数なら番号で選択）。`RESTIC_OP_VAULT` 環境変数でも指定できます。
- 既定の secret reference: `op://<vault>/restic/password`（例: `op://Personal/restic/password`）。旧版の固定値 `op://Private/restic/password` は使いません。
- 使用する reference は `~/.config/restic/1password-ref.txt` に保存されます。
- パスワードは `~/.config/restic/password.dpapi` に Windows DPAPI (CurrentUser) で暗号化してキャッシュされます。同じ Windows ユーザーでのみ復号でき、平文では保存されません。
- 1Password CLI (`op`) がインストールされ、1Password アプリとの CLI 連携が有効で、ロック解除されている必要があります。
- 1Password のアプリ連携は約 10 分で再認証を要求します。30 分ごとのスケジュールタスクから毎回 `op` を呼ぶと Windows Hello のダイアログが出続けるため、バックアップはキャッシュだけを使います。
- WSL 側で同じ問題を避けるには `ksec`（DPAPI）を使います（[ksec](./ksec.md)）。
- 1Password 側でパスワードを変更した場合は、キャッシュを更新します（このときだけ認証ダイアログが出ます）。
  ```powershell
  sync-restic-password.ps1
  ```
- 1Password アプリがスリープしていた直後の初回 `op` 呼び出しは一時的に失敗することがあるため、サインイン確認とパスワード取得は自動でリトライします。
- `RESTIC_OP_REF` 環境変数で secret reference を一時的に上書きできます。
- `password.dpapi` が壊れた・別ユーザーで作られた場合は `sync-restic-password.ps1` で作り直せます（`-Clear` で削除のみ）。

## Node.js / npm

Node.js は mise 管理。PowerShell プロファイルで `mise activate pwsh` を有効にしている（`home/Documents/PowerShell/Microsoft.PowerShell_profile.ps1`）。

- 対話シェルでは実体の `node.exe` が PATH に入る。npm のグローバル bin（`.ps1` シム）は `node.exe` を PATH から探すため、mise の shim だけでは動かない
- プロファイルを読まない GUI アプリ向けに `%LOCALAPPDATA%\mise\shims` もユーザー PATH に追加済み

### npm install -g

`~/.npmrc`（chezmoi: `home/dot_npmrc.tmpl`）で Windows のみ prefix を固定している。

```
prefix=C:/Users/<user>/AppData/Roaming/npm
```

- Node.js のバージョンを上げてもグローバル CLI が残る
- `%APPDATA%\npm` はユーザー PATH に追加済み（`home/.chezmoiscripts/1_windows/run_onchange_after_06_npm_global_path.ps1`）
- Node.js のバージョンごとに入れ直したい CLI は `mise use -g npm:<package>` を使う（mise の npm backend。グローバル設定に記録され、shim が作られる）

> [!NOTE]
> mise の `node.npm_shim`（`npm install -g` 後の自動 `mise reshim`）は Windows では無効。prefix を固定しているため reshim は不要。
>
> npm 11 以降は postinstall script が既定でブロックされる。必要な場合だけ `npm install -g --allow-scripts=<package> <package>` を使う。

## WSL

ref. [WSL のインストール | Microsoft Learn](https://learn.microsoft.com/ja-jp/windows/wsl/install)

`Win-X Alt-A` ターミナル（管理者）を立ち上げて実行

```powershell
wsl --install
```

以下のエラーが出たときは再起動してもう一度実行する

> 必要な機能がインストールされていないため、操作を開始できませんでした。
> エラー コード: Wsl\InstallDistro\Service\RegisterDistro\CreateVm\HCS\HCS_E_SERVICE_NOT_AVAILABLE

Ubuntu のインストールが完了したら、WindowsTerminal の設定が変わっているので取り込む

```powershell
chezmoi re-add C:\Users\n1\AppData\Local\Packages\Microsoft.WindowsTerminal_8wekyb3d8bbwe\
```

### LAN 内の別マシン（Mac 等）から WSL へ SSH 接続する

前提:

- `~/.wslconfig`（chezmoi: `home/dot_wslconfig`）で `networkingMode=mirrored` が有効になっていること（Windows と同じ LAN IP を共有するため `netsh portproxy` は不要）
- `/etc/wsl.conf` で `systemd=true` が有効になっていること

#### 1. WSL (Ubuntu) 側で `openssh-server` をインストール

Ubuntu 24.04 + `systemd=true` では、インストール後に `ssh.socket` が自動でポート 22 の待ち受けを開始する。

```sh
sudo apt update && sudo apt install -y openssh-server
sudo systemctl status ssh.socket
```

#### 2. Windows 側で Hyper-V ファイアウォールを開放（管理者 PowerShell）

`networkingMode=mirrored` では通常の Windows ファイアウォールではなく **Hyper-V ファイアウォール** が WSL へのインバウンドを制御する。

```powershell
New-NetFirewallHyperVRule `
  -Name "WSL-SSH-Inbound" `
  -DisplayName "WSL SSH Inbound (TCP 22)" `
  -Direction Inbound `
  -VMCreatorId '{40E0AC32-46A5-438A-A0B2-2B479E8F2E90}' `
  -Protocol TCP `
  -LocalPorts 22 `
  -Profiles Private `
  -Action Allow
```

#### 3. 接続元（Mac 等）の SSH 設定と接続

`~/.ssh/config` は chezmoi 管理で `conf.d/*.conf` を読み込む構成のため、ホスト定義は `~/.ssh/conf.d/` 配下に置く（例: `~/.ssh/conf.d/wsl.conf`）。
接続先の WSL 内で接続元の 1Password SSH Agent を使うため `ForwardAgent yes` を付ける（macOS 側の `IdentityAgent` は `home/dot_ssh/global.conf.tmpl` で設定済み）。

```sshconfig
Host desk
  HostName <WindowsのLAN IP または <ホスト名>.local>
  User <WSLユーザー名>
  ForwardAgent yes
```

公開鍵を登録して接続・Agent Forwarding を確認する。

```sh
# パスワード認証が有効な状態で公開鍵を登録
ssh-copy-id desk

# 接続確認
ssh desk
ssh-add -L
ssh -T git@github.com
```

※ 鍵ログイン確認後、WSL 側で `~/.ssh` の権限（`chmod 700 ~/.ssh && chmod 600 ~/.ssh/authorized_keys`）を確認し、必要に応じてパスワード認証を無効化する。

#### 補足

- **`git push` 時の 1Password 認証の自動切替**: 通常（Windows から直接 WSL を開くとき）は `home/dot_config/git/config.tmpl` の `core.sshCommand = ssh.exe` で Windows 側の 1Password を使う。SSH 経由では `WSL_INTEROP` や Windows の `PATH` が引き継がれず `ssh.exe` が動かないため、`home/dot_config/fish/env.fish.tmpl` で `$SSH_CONNECTION` と `$SSH_AUTH_SOCK` が両方設定されているときだけ `GIT_SSH_COMMAND=ssh` に上書きし、転送された接続元の 1Password SSH Agent を使うようにしている（ローカルの WSL でも `gpg-agent-ssh.socket` により `$SSH_AUTH_SOCK` が設定されるため `$SSH_CONNECTION` も併せて判定している）
- **WSL の起動状態**: Windows 再起動直後などで WSL が停止していると接続できない
- **IP アドレス対策**: ルーターで DHCP 固定割当にするか、`<ホスト名>.local`（mDNS）や Tailscale 経由を利用する

## 手動インストール

- [PC TV Plus](https://www.sony.jp/software/store/products/pctv-plus/)
- [EasyCanvas (EL Display Hub)](https://www.easynlight.com/en/easycanvas)

## 手動設定・Windows

`Win + I` で設定を開く

### システム

#### ディスプレイ（デスクトップ右クリックからも開ける）

- 夜間モード
  - スケジュール設定

#### サウンド（右下のサウンド右クリックからも開ける）

- スピーカー、マイクを設定

#### 通知

- 追加の設定
  - 外す: Windows のウェルカム エクスペリエンス～
  - 外す: Windows を使用する際のヒントや提案～

#### マルチタスク

- ウィンドウのスナップ
  - 外す: ウィンドウをスナップしたときに、その次にスナップする対象を提案

#### 詳細設定

- ON: タスクの終了

### 個人用設定（デスクトップ右クリックからも開ける）

- ロック画面
  - ロック画面を個人用に設定: 画像
    - トリビアやヒント のチェックボックスを外す
  - ロック画面の状態: なし

### 時刻と言語

- 入力
  - キーボードの詳細設定
    - 規定の入力方式: Google 日本語入力
  - (US キーボード配列になっていないとき) 言語と地域 → 日本語 → 言語のオプション → キーボードレイアウト: 101/102 キー

### タスクバー

- 設定
  - ウィジェットのチェックを外す
- 不要なピン留めを削除

### アプリ

- 規定のアプリ
  - PDF を Acrobat に変更

### アカウント

- パスキー → 詳細オプション
  - パスキー マネージャー の 1Password を有効化

## 手動設定・アプリ

### Google 日本語入力

- キー設定: ATOK
- 入力補助
  - 変換前のアルファベット、数字を半角に設定
- その他
  - ホットキー(Ctrl+Shift)による IME の切り替えを無効化する

### PowerToys

- PowerToys Run
  - Windows System コマンド
    - 「システム コマンドは英語のものではなくローカライズされたものを使用する」チェックを外す
  - ClipboardManager
    - 直接アクティブ化コマンド: `cc`
  - GEmojiSharp
    - 直接アクティブ化コマンド: `:`

### NVIDIA

グラフィックスドライバ更新

### Steam

- 設定 > ストレージ > ドライブを追加 で 外付け SSD 指定、デフォルトに設定

## メディア ストリーミング（REGZA 向け DLNA 共有）

Windows 標準のメディア ストリーミング（DLNA / `WMPNetworkSvc`）を使い、`%USERPROFILE%\Videos\share` 配下の動画だけを REGZA などのテレビに公開する手順。

### 1. ネットワークプロファイルを「プライベート」にする

「パブリック」のままだとファイアウォールでブロックされ、テレビから PC が見えない。

- GUI: `Win + I` → ネットワークとインターネット → Wi-Fi（またはイーサネット）→ 接続中のネットワーク → **プライベート ネットワーク**
- PowerShell（管理者）:
  ```powershell
  Set-NetConnectionProfile -InterfaceAlias "Wi-Fi" -NetworkCategory Private
  ```

### 2. メディア ストリーミングを有効にする

スタートメニューから「メディア ストリーミング オプション」を開くか、以下を実行する。

```powershell
explorer.exe "shell:::{26EE0668-A00A-44D7-9371-BEB064C98683}\0\::{8E908FC9-BECC-40F6-915B-F4CA0E70D03D}\ShareMedia"
```

1. **「メディア ストリーミングを有効にする」** をクリック
2. 対象機器が「許可」になっていることを確認して **「OK」**

> [!NOTE]
> サービスが無効・停止している場合は、管理者 PowerShell で起動しておく。
> ```powershell
> Set-Service WMPNetworkSvc -StartupType Automatic
> Start-Service WMPNetworkSvc
> ```

### 3. 公開フォルダを `%USERPROFILE%\Videos\share` のみに絞る

既定では「ビデオ」ライブラリに `%USERPROFILE%\Videos` 全体が登録されており、`Captures` や `NVIDIA` 等も公開されてしまう。また、**「ピクチャ」「ミュージック」ライブラリ配下にある動画ファイル（カメラ撮影の `.MP4` 等）もまとめて「動画」として公開される**仕様のため、以下の3つをまとめて調整する（実体フォルダや録画・写真取り込み先には影響しない）。

- 「ビデオ」ライブラリ: `%USERPROFILE%\Videos` を外し、`%USERPROFILE%\Videos\share` のみ登録
- 「ピクチャ」ライブラリ: `%USERPROFILE%\Pictures` を外す
- 「ミュージック」ライブラリ: `%USERPROFILE%\Music` を外す

GUI の場合はエクスプローラーの「ライブラリ → ビデオ / ピクチャ / ミュージック」のプロパティ（または Windows Media Player Legacy の「整理 → ライブラリの管理」）から変更できる。

PowerShell で一括設定する場合（一般ユーザー権限で実行可）:

```powershell
$videosDir   = Join-Path $env:USERPROFILE "Videos"
$shareDir    = Join-Path $videosDir "share"
$picturesDir = Join-Path $env:USERPROFILE "Pictures"
$musicDir    = Join-Path $env:USERPROFILE "Music"
New-Item -ItemType Directory -Path $shareDir -Force | Out-Null

Add-Type -TypeDefinition @"
using System;
using System.Runtime.InteropServices;

public static class ShellLibHelper {
    [ComImport, Guid("43826d1e-e718-42ee-bc55-a1e261c37bfe"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
    interface IShellItem { }

    [ComImport, Guid("11a66efa-382e-451a-9234-1e0e12ef3085"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
    interface IShellLibrary {
        void LoadLibraryFromItem(IShellItem psiLibrary, uint grfMode);
        void LoadLibraryFromKnownFolder(ref Guid kfidLibrary, uint grfMode);
        void AddFolder(IShellItem psiLocation);
        void RemoveFolder(IShellItem psiLocation);
        void GetFolders(int lff, ref Guid riid, out IntPtr ppv);
        void ResolveFolder(IShellItem psiFolderToResolve, uint dwTimeout, ref Guid riid, out IntPtr ppv);
        void GetDefaultSaveFolder(int dsft, ref Guid riid, out IntPtr ppv);
        void SetDefaultSaveFolder(int dsft, IShellItem psi);
        void GetOptions(out int plofOptions);
        void SetOptions(int lofMask, int lofOptions);
        void GetFolderType(out Guid pftid);
        void SetFolderType(ref Guid ftid);
        void GetIcon([MarshalAs(UnmanagedType.LPWStr)] out string ppszIcon);
        void SetIcon([MarshalAs(UnmanagedType.LPWStr)] string pszIcon);
        void Commit();
        void Save(IShellItem psiFolderToSaveIn, [MarshalAs(UnmanagedType.LPWStr)] string pszLibraryName, int lsf, out IShellItem ppsiSavedTo);
        void SaveInKnownFolder(ref Guid kfidToSaveIn, [MarshalAs(UnmanagedType.LPWStr)] string pszLibraryName, int lsf, out IShellItem ppsiSavedTo);
    }

    [ComImport, Guid("d9b3211d-e57f-4426-aaef-30a806add397")]
    class ShellLibrary { }

    [DllImport("shell32.dll", CharSet = CharSet.Unicode, PreserveSig = false)]
    static extern void SHCreateItemFromParsingName(string pszPath, IntPtr pbc, ref Guid riid, out IShellItem ppv);

    public static void SetVideosLibraryOnly(string oldPath, string newPath) {
        var lib = (IShellLibrary)new ShellLibrary();
        Guid kfidVideosLib = new Guid("491e922f-5643-4af4-a7eb-4e7a138d8174");
        Guid iidShellItem = new Guid("43826d1e-e718-42ee-bc55-a1e261c37bfe");
        lib.LoadLibraryFromKnownFolder(ref kfidVideosLib, 2); // STGM_READWRITE
        IShellItem newItem, oldItem;
        SHCreateItemFromParsingName(newPath, IntPtr.Zero, ref iidShellItem, out newItem);
        SHCreateItemFromParsingName(oldPath, IntPtr.Zero, ref iidShellItem, out oldItem);
        lib.AddFolder(newItem);
        lib.SetDefaultSaveFolder(1, newItem); // DSFT_DETECT
        lib.RemoveFolder(oldItem);
        lib.Commit();
    }

    public static void RemoveFolderFromLibrary(string kfidGuid, string folderPath) {
        var lib = (IShellLibrary)new ShellLibrary();
        Guid kfid = new Guid(kfidGuid);
        Guid iidShellItem = new Guid("43826d1e-e718-42ee-bc55-a1e261c37bfe");
        lib.LoadLibraryFromKnownFolder(ref kfid, 2);
        IShellItem item;
        SHCreateItemFromParsingName(folderPath, IntPtr.Zero, ref iidShellItem, out item);
        lib.RemoveFolder(item);
        lib.Commit();
    }
}
"@
[ShellLibHelper]::SetVideosLibraryOnly($videosDir, $shareDir)
[ShellLibHelper]::RemoveFolderFromLibrary("a990ae9f-a03b-4e80-94bc-9912d7504104", $picturesDir) # Pictures
[ShellLibHelper]::RemoveFolderFromLibrary("2112ab0a-c86a-4ffe-a368-0de96e47012e", $musicDir)    # Music
```

### 4. キャッシュのリフレッシュ（変更前の動画がテレビに残る場合）

すでに一度メディア ストリーミングを有効にしていた場合、古いファイル一覧がキャッシュ（`CurrentDatabase_*.wmdb`）に残る。管理者 PowerShell で DB をリセットしてサービスを再起動し、Windows Media Player Legacy を数秒起動して再スキャンさせる。

```powershell
# 1. DB 削除＋サービス再起動（管理者 PowerShell）
Stop-Service WMPNetworkSvc -Force
Get-Process wmplayer -ErrorAction SilentlyContinue | Stop-Process -Force
Remove-Item "$env:LOCALAPPDATA\Microsoft\Media Player\CurrentDatabase_*.wmdb" -Force -ErrorAction SilentlyContinue
Remove-Item "$env:LOCALAPPDATA\Microsoft\Media Player\wmpfolders.wmdb" -Force -ErrorAction SilentlyContinue
Start-Service WMPNetworkSvc

# 2. 再スキャン＆公開対象の確認（一般ユーザー PowerShell）
$p = Start-Process "C:\Program Files (x86)\Windows Media Player\wmplayer.exe" -WindowStyle Minimized -PassThru
Start-Sleep -Seconds 6
if (!$p.HasExited) { $p.CloseMainWindow() | Out-Null }
$wmp = New-Object -ComObject WMPlayer.OCX
$videos = $wmp.mediaCollection.getByAttribute("MediaType", "video")
0..($videos.count - 1) | ForEach-Object { $videos.item($_).sourceURL }
```

### 補足

- テレビ（REGZA）からは **「メディアプレーヤー → 動画」** で PC 名を選択して視聴する。

## 初期化手順

### 事前準備

- [事前にバックアップする](backup.md)
- 初期化時、念のため外付け SDD 等は外しておく。

Windows 設定から初期化か、クリーンインストール

### A: Windows 設定から初期化

`Win-I` → システム → 回復 → この PC をリセット → すべて削除する → クラウドからダウンロード

### B: クリーンインストール

[Windows 11 Clean Installation](https://www.microsoft.com/ja-jp/windowsinsider/cleaninstall) にあるように、USB フラッシュ ドライブに Windows インストール メディアを入れて実行する。

> [!WARNING]
> PC にプリインストールされているソフトはインストールされない

> [!NOTE]
> Windows セットアップ画面でシステムストレージのドライブが認識されないことがある
> インテル VMD ドライバー のインストールが必要そう（未確認）
