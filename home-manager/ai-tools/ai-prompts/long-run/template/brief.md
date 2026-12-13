計画フォルダ：<計画フォルダの絶対パス>
作業ディレクトリ：<作業ディレクトリの絶対パス>

最初に、計画フォルダの README.md、progress.md、items.md、pending.md をこの順に読む。他のファイルは必要なときだけ読む。

完了：
- `<計画フォルダ>/done.sh <作業ディレクトリ> [<段階の接頭辞>]` が exit 0 で終わったときだけ完了とする。それまで run を終えない。
- 段階の接頭辞を指定した run は、その段階の項目だけを進める。
- items.md の項目を済み（[x]）にする前に、その項目の判定コマンドを流し、exit 0 で終わることを確かめる。
- 判定コマンドと done.sh は変えない。

判断の規則：
- 操作者には一切尋ねない。AskUserQuestion は使わない。
- README、計画フォルダ、コードで決まるものは決めて、decisions-YYYY-MM.md に記録する。
- 決まらないが取り消せるものは、推奨の選択肢を取って decisions-YYYY-MM.md に記録する。
- 取り消せないもの（main の履歴の書き換え、データの削除、外部への公開、費用が発生するもの）は pending.md に積み、その項目を飛ばして他の項目を進める。
- 担当の質問と承認要求には、この規則に従って answer_prompt で答える。

記録：
- round を閉じるたびに progress.md を上書きし、起きたことを log-YYYY-MM.md に追記する。
- log-YYYY-MM.md には、round ごとに冒頭の書式の 1 行を書く。その後 `python3 -I control-chart.py log-*.md` を流す。手で限界を計算しない。
- control-chart.py が exit 1 で終わったら、新しい変更をマージせず、特殊原因を調べる項目を pending.md に積む（preregistration.md の手順）。exit 2 は記録の書式の誤りなので、直してから流し直す。
- 各区間の最初の 10 round がそろったら、出た限界を control-limits.md に 1 回だけ書く。書いた後は変えない。

行わないこと：
- README の「制約と行わないこと」に書かれた操作。

GitHub API：
- 1 時間 5,000 回の上限を全エージェントで共有する。
- 監視は間隔を空け、gh をループで呼ばない。

復旧：
- 起動時回復で保留になった stream は、引き継ぎ文書を書いてから abandon_stream し、同じ作業を spawn_stream で作り直す。

文脈：
- 進行役の文脈が 70% を超えたら、progress.md を更新してから round を閉じる。

担当の kickoff に必ず入れる注意（hook に拒否されて止まらないため）：
- 操作者に質問しない。AskUserQuestion と ExitPlanMode は使わない。決められないことは最終回答で進行役に返す。
- VCS の書き込みは jj で行い、git は読むだけにする。`jj st` のような別名は使わず `jj status` と書く。fetch は `jj git fetch --remote origin --branch <branch>`。
- `jj git push`、`jj new <rev>`、`jj edit` は、それだけを 1 つのコマンドとして流す（前に `cd <path> &&` を 1 つ付けるのは可）。pipe、`;`、`&&` で他のコマンドとつながない。結果は別のコマンドの `jj log` で確かめる。
- 変数で git のパスを渡すときは `git -C "$R"` のように二重引用符で囲む。
- プロセスは `pkill` で止めず、自分で起動したものの PID を `kill` する。
- 資格情報を持ちうるファイル（`.env` で始まるもの、`.envrc`、`.npmrc`、SSH の設定の置き場所）の名前をコマンドに書かない。環境は `nix develop` で作る。
- `rm` には変数とワイルドカードを使わず、絶対パスを直接書く。
