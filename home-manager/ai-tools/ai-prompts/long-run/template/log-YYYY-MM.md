# 進捗の履歴（YYYY-MM）

追記だけ。月が変わったら新しいファイルを作る。

## round の記録の書式

round を閉じるたびに、このファイルへ 1 round 1 行で追記する。`control-chart.py` が `round <数字>` で始まる行だけを読む。

```
round <n> | <ISO 8601 の時刻> | model=<モデル ID> | prompts=<generated の revision> | base=<revision> | item=<項目 ID> | scenarios=<通過>/<全体> | predictions=<一致>/<全体> | cost_usd=<値> | redo=<やり直した項目の数> | holdout_queries=<テストセットへの問い合わせ回数>
```

- `n` は月をまたいで増やす。前の行より小さい番号は読み込みで拒否される。
- 管理図の区間は `model` が変わった行から始まる。`prompts` と `base` は変更の対象なので、区間を切らず記録だけする。
- scenario を持たない計画は `scenarios=0/0` と書く。全体が 0 の点は、その指標の管理図から除かれる。
- `cost_usd` は 0 以上の数、ほかの欄は 0 以上の整数。通過と一致は全体を超えない。

## 管理図の流し方

round を閉じるたびに、この計画フォルダで次を流す。月が複数あるときは、古い順にすべてのファイルを渡す。

```
python3 -I control-chart.py log-*.md
```

exit 0 は外れた点なし、exit 1 は外れた点あり（`out round=...` の行）、exit 2 は入力の誤り。外れた点が出たら `preregistration.md` の手順に従う。`control-limits.md` には、各区間の `status=limits` の行の下に出た限界を、区間の最初の 10 round がそろったときに 1 回だけ書き、その後は変えない。

## <時刻>

- <起きたこと>
