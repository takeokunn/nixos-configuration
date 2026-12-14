# Evaluator guard

The `guard-evaluator` hook blocks writes to evaluator paths and blocks access to the reserved evaluation data. An operator-authorized evaluator update can use `ALLOW_EVALUATOR_EDIT=1` at the start of a Bash command. The override does not permit access to reserved data.

The Bash check matches path and write-operation text in the command. It does not resolve variables or symbolic links, inspect writes inside scripts, or see Codex `apply_patch` calls. The hook therefore supplements evaluator digest verification; it does not replace it.
