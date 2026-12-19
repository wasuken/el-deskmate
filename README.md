# deskmate

Emacs の子フレーム（利用できない場合はサイドウィンドウ）にアニメーションするペットを表示します。状態に応じたアニメーションと SVG 吹き出し、イベント通知、定期ジョブ、優先度付き発話、PC の状態を示す机の表示を備えます。

Emacs 30.1 以上の GUI と GIF 表示に対応したビルドが必要です。机には SVG 表示と専用の PNG 素材が必要です。ペット本体は Emacs の標準ライブラリで動作します。オプションのプラグインは対応する機能や OS のコマンドが利用できる場合に動作します。

## インストール

このディレクトリを任意の場所に配置し、Emacs の load-path に追加してください。画像素材は別途用意し、キャラクターパックの JSON または GIF ディレクトリを指定してください。

```elisp
(add-to-list 'load-path (locate-user-emacs-file "site-lisp/el-deskmate/"))
(require 'deskmate)

(setq deskmate-pack-file (locate-user-emacs-file "pet/pack.json")
      deskmate-sleep-delay 300
      deskmate-plugins '(process ghostel slime flymake git idle jobs desk)
      deskmate-jobs '(system disk reboot pacman)
      deskmate-desk-directory (locate-user-emacs-file "pet/desk/"))

(add-hook 'emacs-startup-hook
          (lambda ()
            (when (display-graphic-p)
              (deskmate-mode 1))))
```

有効にするプラグインとジョブは必要に応じて選択してください。デフォルトではプラグインと定期ジョブの選択は空です。既存の GIF ディレクトリを使う場合は deskmate-pack-file を nil にして deskmate-assets-directory を指定してください。パック内の画像パスはマニフェストのあるディレクトリからの相対パスです。キャラクターの素材や利用条件は使用するパックに従ってください。

## 操作

- M-x deskmate-mode で起動・停止します。
- クリックまたは SPC で反応し、ダブルクリックまたは n で別の動作を表示します。ドラッグで位置を変更でき、r で初期位置へ戻せます。
- M-x deskmate-hide で表示を切り替えます。M-x deskmate-play でパック内のアニメーションを選択します。
- M-x deskmate-history で発話履歴、M-x deskmate-doctor で診断情報を表示します。
- desk プラグインの机をクリックするか M-x deskmate-top でジョブと発話の一覧を表示します。r で選択中のジョブを実行し、g で更新します。
- M-x deskmate-desk で机の表示を切り替えます。deskmate-start-jobs / deskmate-stop-jobs で定期ジョブを操作します。

## 公開 API

- deskmate-mode / deskmate-mode-hook / deskmate-hide / deskmate-doctor
- deskmate-set-state / deskmate-snapshot / deskmate-register-source / deskmate-unregister-source / deskmate-emit
- deskmate-say / deskmate-history / deskmate-react
- deskmate-default-instance / deskmate-instance-view / deskmate-view-frame
- deskmate-view-mode / deskmate-view-mode-map / deskmate-view-mode-hook / deskmate-after-draw-functions / deskmate-play
- deskmate-pack-file / deskmate-labels / deskmate-sleep-delay / deskmate-assets-directory / deskmate-desk-directory
- deskmate-define-plugin / deskmate-open-source / deskmate-close-source / deskmate-emit-source
- deskmate-define-job / deskmate-job-process / deskmate-status

例として、起動後に以下を評価すると状態と発話を変更できます。

```elisp
(deskmate-set-state 'happy)
(deskmate-say "こんにちは！")
```

deskmate-after-draw-functions は描画後に子フレーム（サイドウィンドウ表示の場合は nil）を引数として呼ばれます。個人のウィンドウ調整はこのフックに登録できます。設定項目は M-x customize-group RET deskmate RET でも参照できます。

## テスト

リポジトリのルートで次のコマンドを実行すると、Emacs 標準の ERT でテスト一式を実行できます。

```sh
emacs -Q --batch -l test/run-tests.el
```

プラグインの起動と停止、プロセス・Ghostel・Flymake・Git などの通知、定期ジョブ、通知ルール、優先度付き発話、机の描画とジョブ一覧を検証します。テストは一時ファイルと仮想時計、描画のモックを使用するため、GUI や個人設定、画像素材の準備は不要です。一部のプロセステストでは Unix 系の基本コマンドを使用します。

## クレジット

Emacs のコンパニオン本体の一部は [elpet](https://github.com/vritser/elpet) (MIT) に由来します。元の著作権表示と MIT ライセンスは [LICENSE-elpet](LICENSE-elpet) に収録しています。画像素材は同梱していません。
