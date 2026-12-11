# Correctness

Read changed files and trace callers, error handling, and the observable contract. Account for each changed file and identify unread scope. Follow dependencies that identifier search can miss: wire formats, database columns, other languages reading the same data, feature flags, and consumers several hops away. Verify the state and input that reach each suspected failure.

For UI changes, inspect the accessibility tree, keyboard navigation, and accessible names against the applicable accessibility standard. Missing browser access is a verification gap, not evidence of a UI defect. Record checked concerns and their evidence under Cleared.
