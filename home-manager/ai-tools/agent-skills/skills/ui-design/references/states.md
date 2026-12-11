# Data states

Design the states below for each object whose data loads, fails, can be empty, or depends on permissions.

## Display states

- Empty, first use or zero results: explain why it is empty and offer the main action; never a bare blank.
- Loading: match the feedback to the wait (instant, about a second, ten seconds or more with progress).
- One or a few items: the list layout still reads correctly with a single row.
- Many items: pagination, virtualization, search or filters, default sort, and a display limit.
- Error: the cause and the next step, kept on screen rather than in a disappearing toast.
- No permission, or an action waiting on a condition (hide versus disable is decided under "Places and entries").
- Stress values: very long strings, missing names or values, references to deleted or disabled records, boundary
  dates and time zones.

## Operation by state

For each main operation (create, view, edit, delete, bulk actions):

- Before: whether it is possible, and why not when it is not.
- In progress: duplicate submission prevented, progress visible.
- Success: where the result appears, and whether it can be undone.
- Failure: the input is preserved and a retry path exists.
- Partial success: how a bulk operation shows and recovers the failed part.
- Conflict: concurrent edits by others and operations on stale data.
