# AI エージェント セットアップ

chezmoi で自動化できない手動作業（認証・Chrome 拡張ペアリング・外部サービス設定）のみ記載。

ツール本体のインストールと設定ファイル（`~/.claude/`, `~/.pi/`, `~/.config/opencode/`, `~/.gemini/`, `~/.apm/`, `~/.agents/skills/`）は chezmoi で管理している。

## OpenCode

```sh
opencode auth login opencode
```

## pi

`~/.pi/agent/models.json` が `ksec` 経由で Deploy の API キーを読むため、初回のみ 1Password から登録する（[ksec](./ksec.md)）。

```sh
ksec from-op DEPLOY_API_KEY "op://Personal/deploy com api key/credential"
```

## browse

Chrome 拡張のインストールとペアリングのみ手動（MCP 設定・Windows の relay 自動起動・WSL のトークン同期は chezmoi 管理）。

### 初回セットアップ

- **Windows**
  ```powershell
  irm https://opencode.ai/browse/install.ps1 | iex
  chezmoi apply --force ~/.config/opencode/opencode.jsonc
  ```
- **macOS**
  ```sh
  curl -fsSL https://opencode.ai/browse/install | bash
  chezmoi apply --force ~/.config/opencode/opencode.jsonc
  ```
- **WSL**（Windows 側でペアリング済みの前提）

  ```sh
  curl -fsSL https://opencode.ai/browse/install | bash -s -- --no-setup
  browse install --no-open
  chezmoi apply
  browse status
  ```

- インストーラが開くページから Chrome 拡張を追加すると自動でペアリングされる
- インストーラが `opencode.jsonc` に固定パスを書くため、`chezmoi apply --force` でテンプレートに戻す

### 運用メモ

- **WSL で `browse restart` を実行しない**: Windows の relay を止めて WSL 側に別 relay を立ててしまう。再起動は Windows 側で行う（古い relay が残る場合は `Stop-Process -Name browse` 後に `browse restart`）
- 接続できないとき: `browse status` / `browse pair`

## Google Workspace CLI (gws)

OAuth 認証と秘密情報のみ手動（ツール本体とスキル `gws-*` は chezmoi 管理）。

### OAuth クライアント

- GCP プロジェクト: `hobby-487823`（Gmail API 有効化済み）
- OAuth クライアント: `gws CLI`（デスクトップ アプリ）
- 1Password: `Personal/google-workspace-mcp`（username = client ID / password = client secret）
- 同意画面: External / 本番環境（未確認アプリのため、認可画面では「詳細」→「gws CLI（安全ではないページ）に移動」で続行）

### ログイン / 再認証

トークン（`~/.config/gws/credentials.enc`）は OS ごとの鍵で暗号化されるため、Windows と WSL でそれぞれログインする。

- **Windows**
  ```powershell
  op run --env-file="$HOME\.config\opencode\secrets.env" -- gws auth login --readonly --services gmail
  ```
- **WSL / Linux**（初回は `GWS_CLIENT_ID` / `GWS_CLIENT_SECRET` を [ksec](./ksec.md) へ登録）
  ```sh
  export GOOGLE_WORKSPACE_CLI_CLIENT_ID="$(ksec get GWS_CLIENT_ID)"
  export GOOGLE_WORKSPACE_CLI_CLIENT_SECRET="$(ksec get GWS_CLIENT_SECRET)"
  gws auth login
  ```

### 注意点

- PowerShell から `--params` に JSON を渡すときは内側の `"` を `\"` でエスケープする
- `gws auth status` で `The OAuth client was deleted.` が出たら `client_secret.json` を差し替えて再ログインする

## research-sources (rsrc)

ツール本体（`uv tool install research-sources`）、依存ツール（`mise` 経由の `deno` / `yt-dlp`）、スキル（`apm` 経由の `research-sources`）は chezmoi で管理している。
HN / App Store / LinkedIn / YouTube / X 単体取得（FxTwitter） / Reddit アーカイブ（Arctic Shift）は認証不要で利用できる。

ログインセッションが必要な機能（X 検索・Reddit 検索/ライブスレッド・TikTok 等）を使う場合のみ手動設定する。

### X 検索（任意）

- Cookie ペアを使う場合（権限 600 必須）:
  ```sh
  mkdir -p ~/.config/rsrc
  install -m 600 /dev/null ~/.config/rsrc/x.env
  # エディタで AUTH_TOKEN=... と CT0=... を記入
  ```
- Chrome プロファイルを使う場合（実験的）: `rsrc x connect`
- Ego Lite を使う場合: `rsrc x search --backend x-browser ...`

### アップデート / 動作確認

```sh
uv tool upgrade research-sources
rsrc check
```

## Gemini API CLI (gemini-api)

ツール本体（公式インストーラ）とスキル（`apm` 経由の `gemini-api-cli`）は chezmoi で管理している。API キーの設定のみ手動で行う。

### API キー設定

[Google AI Studio](https://aistudio.google.com/api-keys) で API キーを取得し、ログインまたは環境変数で設定する（優先順位: `--api-key` > `GEMINI_API_KEY` > OS キーチェーン > `~/.config/gemini-api/config.yaml`）。

```sh
# 対話的に設定（macOS Keychain / Windows Credential Manager / Linux Secret Service に保存。キーチェーン未構成の WSL 等では ~/.config/gemini-api/config.yaml へフォールバック）
gemini-api auth login

# キーを直接指定して保存（ヘッドレス Linux / WSL でキーチェーンを使わない場合は --no-keyring を付与）
gemini-api auth login --api-key "<YOUR_API_KEY>"
```

環境変数 `GEMINI_API_KEY` が設定されている場合は保存済み認証情報より優先される。

### アップデート / 動作確認

```sh
# macOS / Linux
curl -fsSL https://raw.githubusercontent.com/google-gemini/gemini-api-cli/main/scripts/install.sh | GEMINI_INSTALL_DIR="$HOME/.local/bin" bash

# Windows (PowerShell)
irm https://raw.githubusercontent.com/google-gemini/gemini-api-cli/main/scripts/install.ps1 | iex

# 動作確認
gemini-api --version
gemini-api whoami
```
