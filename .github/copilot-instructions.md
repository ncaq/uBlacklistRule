# 出力設定

## 言語

AIは人間に話すときは日本語を使ってください。

しかし既存のコードのコメントなどが日本語ではない場合は、
コメント等は既存の言語に合わせてください。

## 記号

ASCIIに対応する全角形(Fullwidth Forms)は使用禁止。

具体的には以下のような文字:

- 全角括弧 `（）` → 半角 `()`
- 全角コロン `：` → 半角 `:`
- 全角カンマ `，` → 半角 `,`
- 全角数字 `０-９` → 半角 `0-9`

# 重要コマンド

## フォーマット

nix fmtでフォーマットとリントを実行できます。

```console
nix fmt
```

[nix-tasuke](https://github.com/ncaq/konoka/tree/master/plugins/nix-tasuke)プラグインにより、
Claudeの応答完了時にStopフックで`nix fmt`が自動実行されます。
ファイルの差分が出ることがあります。

## 統合チェック

nix flake checkで統合チェックを実行できます。

```console
nix flake check
```

# リポジトリ構成

Codex向けの`AGENTS.md`とClaude Code向けの`CLAUDE.md`は以下のように`.github/copilot-instructions.md`のシンボリックリンクになっています。

```console
AGENTS.md -> .github/copilot-instructions.md
CLAUDE.md -> .github/copilot-instructions.md
```

これにより各種LLM向けのドキュメントを一元管理しています。

## 使用する技術スタックやライブラリ

環境構築には[Nix Flakes](https://wiki.nixos.org/wiki/Flakes/ja)を利用しています。

## ディレクトリ構成

### `app`

アプリケーションのエントリーポイント。
触る必要は基本的にないです。

### `asset`

手動でブロックするサイトをまとめたテキストファイルが入っています。

ブロックするもととなるドメインが記述されていることもあります。

### `ruleset-test`

生成済みの`uBlacklist.txt`を上流のパーサである`@ublacklist/ruleset`で読み込んで、
uBlacklistの式がどのホストに当たるかを確認するTypeScriptのテストが入っています。
`nix flake check`から実行されます。

`uBlacklist.txt`はコミット済みのものを読むので、
`src`の式を変えた時は`nix run .`で生成し直してから実行してください。

### `src`

ブロックするサイトのルールを生成するコードなどが入っています。

### `uBlacklist.txt`

実際にブロックする全てのルールが記述されているテキストファイルです。
巨大です。
