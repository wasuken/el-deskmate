<!-- Section layout inspired by https://architecture.md/ -->
<!--
出典: ARCHITECTURE.md Template by timajwilliams (https://github.com/timajwilliams/architecture)。
archmd により節・見出し・説明を再構成し、ID マーカーと更新ルールを追加。
SPDX-License-Identifier: Apache-2.0
ライセンス全文: https://www.apache.org/licenses/LICENSE-2.0.txt
再配布時はこの表示を保持し、Apache-2.0 全文と archmd notices の出典表示を同梱する。
この表示はテンプレート・ルールに適用され、記載対象プロジェクトのライセンスは指定しない。
-->

# Architecture Overview

<!-- arch:project-structure | Project layout | Map the main directories to their responsibilities. -->

## Project layout

| 場所 | 責務 |
| --- | --- |
| ルートの `deskmate*.el` | Emacs パッケージの本体、状態管理、描画、ジョブ実行、設定・素材の管理 |
| `plugins/` | Emacs の作業を監視するプラグインと、OS の状態を取得する定期ジョブ |
| `test/` | ERT テスト、仮想時計・描画モックなどの共通処理 |

画像素材は利用者が別途用意する。設定方法と公開 API は [README.md](README.md) を参照。

<!-- arch:high-level-diagram | System map | Show the system overview and connections between major components. -->

## System map

```mermaid
flowchart TD
    A[Emacs のフック・プロセス] --> P[監視プラグイン・コンパイル連携]
    P --> E[イベント受付]
    P --> S[発話キュー]
    E --> M[ペットの状態管理]
    O[OS の情報] --> J[定期ジョブ・実行キュー]
    C[外部コマンド] --> J
    J --> R[通知ルール]
    J --> W[watchdog]
    R --> S
    W --> S
    S --> M
    M --> V[ペット・吹き出しの描画]
    F[ローカルの素材・表示設定] --> V
    O --> D[机の表示]
    J --> D
    J --> T[ジョブ一覧]
    S -->|発話履歴| T
```

各部品は同じ Emacs プロセス内で動作し、フック・タイマーと非同期プロセスを利用する。

<!-- arch:core-components | Components | Describe each central module and the responsibility it owns. -->

## Components

| ファイル | 責務・変更箇所 |
| --- | --- |
| `deskmate.el`、`deskmate-custom.el` | グローバルモードの起動・停止、選択したプラグインの読み込み、利用者向けの設定 |
| `deskmate-core.el` | プラグインの登録・起動・停止、`deskmate-react` による発話の受付、待ち時間・重複・クールダウンの管理 |
| `deskmate-model.el`、`deskmate-state.el` | インスタンスの生存期間、活動・発話・一時的な状態要求と表示状態の決定 |
| `deskmate-events.el`、`deskmate-compilation.el` | イベントの検証と重複・順序の管理、コンパイルの開始・終了から活動イベントへの変換 |
| `deskmate-view.el`、`deskmate-render.el`、`deskmate-bubble.el` | 子フレームとサイドウィンドウ、描画資源の管理、GIF アニメーション、SVG 吹き出し、操作と後片付け |
| `deskmate-assets.el`、`deskmate-pack.el`、`deskmate-persist.el` | キャラクターパックの検証・導入、アニメーションの選択、表示設定の保存・復元 |
| `deskmate-jobs.el`、`deskmate-queue.el` | ジョブの登録・読み込み・定期実行、優先度順の直列実行、重複登録の抑制、非同期プロセスの出力とタイムアウトの管理 |
| `deskmate-rules.el`、`deskmate-watchdog.el` | ジョブの値に対する通知・無視・復旧の判定、起動時の異常報告、連続失敗したジョブの隔離と全ジョブ停止 |
| `deskmate-desk.el`、`deskmate-desk-draw.el` | システムの測定値とジョブの状態から机の表示状態を更新し、SVG の描画と子フレームを管理する |
| `deskmate-top.el` | ジョブの実行状況・発話履歴の一覧表示、ジョブの手動実行 |
| `plugins/deskmate-{process,ghostel,slime,flymake,git,idle}.el` | 各機能の活動イベントや反応をコアへ伝える。監視対象の追加・変更箇所 |
| `plugins/deskmate-job-{system,disk,reboot,pacman}.el` | CPU・メモリ・温度、ディスク空き容量、再起動の要否、更新件数の取得。ジョブの追加・変更箇所 |

プラグインは `deskmate-define-plugin`、ジョブは `deskmate-define-job` で登録する。利用者独自のジョブは `deskmate-job-directory` からも読み込める。ジョブは結果を alist で返し、通知内容は `deskmate-rules` で指定する。

<!-- arch:data-stores | Data stores | Name persistent stores and their tables or collections without detailed schemas. -->

## Data stores

- `deskmate/state.json`（Emacs の設定ディレクトリ内、`deskmate-state-file` で指定する表示設定）
- `deskmate/packs/<pack-id>/`（Emacs の設定ディレクトリ内、導入済みキャラクターパック）

<!-- arch:external-integrations | External services | Identify outside services and the reason each connection exists. -->

## External services

- Emacs のコンパイル・プロセス・Flymake、任意導入の Ghostel・SLIME・Magit のフックや API から作業状況を取得する。
- Linux の `/proc`、`/sys`、ファイルシステム情報、カーネルモジュールディレクトリから OS の状態を取得する。
- Arch Linux の `checkupdates` を利用し、更新件数を取得する。
- NS（macOS）環境では利用可能な場合に `rsvg-convert` で吹き出しの SVG を PNG に変換する。

<!-- arch:deployment-infrastructure | Build and deploy | Outline where the system runs and how changes reach it. -->

## Build and deploy

- Emacs Lisp パッケージとして GitHub リポジトリから straight.el または load-path 経由で読み込む。
- パッケージの要求バージョンは Emacs 30.1 以上。主な対象環境は Arch Linux 上の Emacs 31 GUI。
- GIF 表示が必要。机の表示には SVG と別途用意した PNG 素材を使う。

<!-- arch:decisions | Key decisions | Summarize each decision and its reason in one line. -->

## Key decisions

- 描画は本体が担当し、監視プラグインはイベントや反応、ジョブは測定値を渡すことで表示への依存を抑える。
- プラグインとジョブは明示的に選択されたものを起動する。設定の初期値は空。
- ジョブと発話の優先度は処理順を決める。0 はアイドル用、1〜9 は通常処理、10 はコアの警報用とし、優先度 10 の発話は待機時間による期限切れの対象外とする。
- 発話は入力が落ち着いてから行い、連続表示を抑制する。
- 机では CPU 使用率をハムスター、メモリ使用率をノート PC の円グラフ、ジョブ待ち件数と通知中のルール数を紙の量で表す。

<!-- arch:security-considerations | Security | Summarize access boundaries and protections for sensitive information. -->

## Security

- ペットの通知・イベント処理は Emacs 内で完結する。
- キャラクターパックの素材パスはマニフェストのディレクトリ内に制限し、ローカルアーカイブの展開時はエントリ名とチェックサムを確認する。
- ジョブの外部コマンドは `deskmate-job-process` を経由し、標準出力・標準エラーの分離と実行終了時の資源解放を本体で管理する。
- 保存するのは表示設定と素材で、実行中の活動・ジョブ結果・発話履歴はメモリ上で管理する。

<!-- arch:dev-testing-environment | Development and testing | Name essential development tools and checks and link to setup instructions. -->

## Development and testing

- 本体は Emacs の標準ライブラリで動作する。開発時の設定・利用方法は [README.md](README.md) を参照。
- 全テストはルートで `emacs -Q --batch -l test/run-tests.el` を実行する。ERT と仮想時計、一時ファイル、描画モックを用いるため、GUI や画像素材は不要。

<!-- arch:future-considerations | Roadmap and known debt | Record likely architectural changes and unresolved design constraints. -->
<!-- arch:project-identification | About this project | Identify this project, its repository and maintainers, and its last reviewed date (YYYY-MM-DD). -->

## About this project

- el-deskmate は Emacs 内で動くキャラクターコンパニオン。
- リポジトリは [wasuken/el-deskmate](https://github.com/wasuken/el-deskmate)。
- 作者は wasuken（`deskmate.el` の Author 欄）。一部のコードは elpet に由来する。
- 最終確認日は 2026-12-21。

<!-- arch:glossary | Glossary | Define local terminology that a new contributor needs to understand. -->

