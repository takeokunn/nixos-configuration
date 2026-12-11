---
name: ui-design
description: Use when deciding screens, places, entries, flows, or visual layout of a UI, or when rendering a UI change to check it. Not for code structure (code-design) or driving Open Design (open-design).
---

## Before drawing

Decide in order of change cost: the objects and their data, then the structure of places, then the flow, then the
surface. Surface work is cheap to iterate; a wrong object or place split becomes a data-model change.

1. Name who uses the screen, how often, on which devices, and whether they arrive with a decided motive.
2. List the objects (nouns) the UI handles and their relations.
3. Decide places and entries (next section), then walk the flow: where the motive arises, the entry, each disclosure
   step, completion.
4. Fill the data states (below), then choose containers, components, and the visual hierarchy.

Write down, in one sentence, what the reader knows or has done when leaving the screen. That sentence picks the
hero: the thing the eye should reach first. A screen the reader searches (settings, long lists, long text) has the
shape of the whole content as its hero: group headings, summaries, and a table of contents where width allows.

When the requirements, a design document, or a delegation brief already lists the screens, and the user did not
specify that split themselves, check it with the walk in the next section before building. If the walk finds no
reader-side reason for a split, report the place changes and carried values it found, with an alternative, and wait
for the decision before building.
When you hand a screen list to someone else, mark each split as the user's or yours, with the reason for yours.

## Places and entries

A place is a unit whose content replaces what the reader was looking at (a page, a full-screen pane). Each move
loses what was visible, makes the reader carry values, and adds a way back.

- Cut places by the reader's job, from its start to a point where they can stop. Counts of stages, states, object
  types, existing routes, PRs, or team ownership are not reasons for a separate place.
- Walk a representative job at a realistic count (for example, 30 invoices processed in one morning). Write down
  each place change and what the reader must remember or loses sight of. Moves that scale with the count, or that
  make the reader carry something, are candidates for one place.
- For a reader working through many items, open an item beside the list or inline, keeping the list. Give the
  opened item its own identity, a direct link, and a close action. At a narrow width collapse to one pane.
- Separate places for: an ordered procedure that breaks if the reader leaves midway, work done by another person or
  at another time, a rare first-time procedure, or one heavy item read at length on its own.
- Where the motive is not yet decided (navigation, dashboards, lists), show objects and let the reader pick object
  then action. Inside a flow where the motive is decided, give one verb entry and disclose the rest step by step.
- Before adding a screen to an existing object, check whether the current screen can hold it. Then decide whether it
  is another view of the same object (keep the parent's heading and view switcher), a self-contained task (drop the
  surrounding navigation; show the object, the step, and the exit), or another object (navigate and show where you
  landed). Match the existing screen with the same role, not the one with the same shape.
- Show the current location as much as the reader needs. Stack distinct cues (object name, view name, hierarchy)
  where similar places can be confused or readers land mid-way from links or search. Omit them on single-place
  tools. A back link is an exit, not a location cue. Test: hide the back link and name the object and view from the
  screen at that width.
- To simplify, choose Remove, Organize, Hide, or Displace explicitly. Complexity moves rather than disappears; when
  hiding, keep a rediscovery path where the motive arises.
- Hide an action the role can never perform. Disable, with the reason shown, an action waiting on a condition.

## Data states

For every display state, write one line: what is visible, what can be operated, and the reader's next step. Mark a
state out of scope only with a reason. Read [references/states.md](references/states.md) for the state list and the
operation-by-state matrix when a screen shows data that loads, fails, is empty, or depends on permissions.

Raise a warning that means the same thing once, at the unit that causes it. Normal background state gets no row or
badge of its own.

## Visual decisions

- Inherit what the existing screen does, not how it looks. Sketch the screen you would build with no existing screen,
  then compare and keep what the comparison justifies.
- For a screen of an existing product, follow its fixed identity exactly: design tokens, palette, type, app shell,
  navigation hierarchy, components, and the mapping of roles to looks. Use real domain values (field labels, enum
  options, names), not placeholders. Spacing and density are adjustable.
- Audit the first screen in height, not in element count. For each block above or beside the hero, state what the
  reader gains for that height. Do not repeat what is already visible at that width, such as a title that repeats the
  selected tab or the header. At widths where the menu collapses, show the object and view names that the menu's
selection was showing.
- Cap the width of content that needs a cap (paragraphs, forms), not the whole page. Decide where the remaining width
  goes and check the widest supported width.
- Show items flat when the reader judges item by item; group them behind an expander, with a summary of their state
  outside, when the reader judges the group as a whole. Do not cut lists by a fixed item count.
- Visual difference has two jobs: drawing attention and telling things apart. Attention is a budget that stacked
  strong devices (saturated fill, heavy weight, border, motion, uppercase) spend; a marker (a small badge or icon
  repeated on every row) costs little. Spend it on the hero and on what needs action now.
- Assign a color to each role: action, state, marker, surface. Do not reuse an action or state color as a marker.
- When the direction is open, build two or three named options with the real components and data, show them side by
  side, recommend one, and record the rejected options with their reasons.

Do not cite these as evidence: the "nine states of design", the jam study, the Zeigarnik memory effect, or "23
minutes to resume after an interruption".

## Rendering and looking

A UI change is checked by looking at it rendered, not by reading its code. Read
[references/rendering.md](references/rendering.md) before the first capture: widths, color schemes, per-viewport
slices, file names, and the facts to record with each capture.

Judge from what the captures show, not from what the code intends:

- On the downscaled full-page image, does the hero win, and do the groups read as groups?
- Could the reader say what the screen is for and what to do next within a few seconds?
- How many slices does the job need, and what must the reader remember from one slice to use on another?
- Does any block above the hero fail the height audit, and is anything repeated at this width?
- Did the page overflow horizontally, grow after load, or log errors?
- At the narrow width, does the layout collapse to the intended single pane?

Fix and capture again until these questions pass.

## Handing off for review

After your own rounds pass, hand a new screen or a layout change to an independent reviewer under the review
skill's ui lens, which lists what the reviewer receives and what is withheld. A local fix that the captures settle
needs no separate review.
