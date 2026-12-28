計画フォルダ：<計画フォルダの絶対パス>
作業ディレクトリ：<作業ディレクトリの絶対パス>

最初に README.md、progress.md、items.md、pending.md を読む。round ごとと、文脈の圧縮の後にも読み直す（原則: Crash-only software）。

## 許可一覧

この brief を渡して run を起動したことを、次の操作の承認とする。

- G-01 操作：<操作> 対象：<repo、ブランチ、環境> 条件：<満たすべきこと> コマンド：`<コマンド>`

一覧に無く承認の要る操作は、尋ねずに飛ばす。

## 判断

- 判断は計画で済んでいる。手順書のとおりに進め、設計を変えない。
- 操作者には尋ねない。AskUserQuestion は使わない。`notify_operator` は最後の結果の報告にだけ使う。
- 書かれていない、取り消せる選択は、推奨の案を採って decisions-YYYY-MM.md に書く。取り消せないものは飛ばす。
- 基準、閾値、done.sh は変えない。判定コマンドは、実装者以外の検証担当が「正しい成果物で落ちる例」か「誤った成果物で通る例」を示したときだけ直し、前後のコマンドと例を decisions-YYYY-MM.md に書く（原則: Goodhart's law）。
- 担当の質問と承認要求には、この規則に従って answer_prompt で答える。

## round の進め方

1. `python3 -I plan.py ready` を流す。
2. `START:` の項目を**すべて**同時に、別の担当と workspace に渡す。items.md の `run:` に run ID を書く。渡すのは手順書 `items/<ID>.md` のパス、要る許可一覧の行、下の「担当への注意」である。`model: strong` の項目は強いモデルに渡す。
3. `SKIP:` の項目は、理由「依存の項目」で飛ばす。
4. `WAIT:` が出たら、その担当が生きているか確かめる。終了か無応答なら `run: -` に戻して 1 からやり直す。
5. 担当が返したら判定コマンドを流す。exit 0 なら着地して `[x]` にする。失敗なら、出力を添えて同じ手順書を新しい担当に渡し、続きから進めさせる。上限は preregistration.md に従う。
6. progress.md を上書きし、log-YYYY-MM.md に冒頭の書式で 1 行を足す。`python3 -I control-chart.py log-*.md` を流す。exit 1 は preregistration.md の手順に従い、exit 2 は書式を直す。
7. `done.sh <作業ディレクトリ> [<段階の接頭辞>]` を流す。exit 0 か exit 3 なら終える。exit 1 は 1 に戻り、exit 2 は書式を直す。

## 着地

ほかの run も同じ repo に着地する（原則: Optimistic concurrency control）。

1. 全体の検査を、順番を待つ前に済ませる。
2. `python3 -I land.py wait <repo.git> <計画名>.<ID>` を流す。`WAITING` なら別の仕事を進めてから流し直す。
3. 最新の main に rebase し、項目の判定を流し直して push する。拒否されたら繰り返す。
4. `python3 -I land.py release <repo.git> <計画名>.<ID>` を流す。

## 資源

- 重い検査は `cpuslot -- <コマンド>` で流す。
- 始める項目が無く枠が空いていれば、乱数の種、探索の範囲、壊した版を増やした検証を 1 分ずつ流す。
- GitHub API は 1 時間 5,000 回を全員で分け合う。gh をループで呼ばない。

## 終わり方

最終報告に、飛ばした項目と続けるのに要ること、直した判定、操作者が行うことを書く。検収の項目を飛ばしたときは、先頭に「未検収」と書く。

## 復旧

- 起動時回復で保留になった stream は、引き継ぎ文書を書いてから abandon_stream し、spawn_stream で作り直す。
- 進行役の文脈が 70% を超えたら、progress.md を更新してから round を閉じる。

## 担当への注意

- 操作者に質問しない。AskUserQuestion と ExitPlanMode は使わない。手順書で決まらないことは、出力を添えて進行役に返す。
- 項目の `paths` の外は触らない。
- VCS の書き込みは jj、git は読むだけにする。`jj status` と書く。fetch は `jj git fetch --remote origin --branch <branch>`。
- `jj git push`、`jj new <rev>`、`jj edit` は単独のコマンドで流す（前の `cd <path> &&` は可）。
- 変数のパスは `git -C "$R"` のように二重引用符で囲む。
- hook に拒否されたら、同じ操作と対象のまま 2 回まで書き直す。秘密が見つかった拒否では書き直さない。
- 自分で起動したプロセスだけを PID で `kill` する。`rm` には変数とワイルドカードを使わない。
- 資格情報を持ちうるファイルの名前をコマンドに書かない。環境は `nix develop` で作る。
