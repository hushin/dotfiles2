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
