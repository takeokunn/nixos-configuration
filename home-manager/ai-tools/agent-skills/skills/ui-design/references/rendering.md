# Rendering a UI for review

Use the Playwright MCP tools (`browser_navigate`, `browser_resize`, `browser_emulate_media`, `browser_evaluate`,
`browser_take_screenshot`, `browser_console_messages`, `browser_network_requests`). When the runtime has no
Playwright MCP, report that the rendered check could not run and which captures are missing.

## Captures

1. Drive each state to check through a URL, fixture, or seed data, not by hand-editing the page.
2. Capture at 390×844 (phone), 1440×900 (desktop), and the widest width the product supports (2560×1440 when
   unspecified). For each, call `browser_resize`, then `browser_navigate`. A new screen or a layout change gets every
   width and scheme; a local fix gets the widths and schemes it can affect, named in the report.
3. When the page responds to `prefers-color-scheme`, capture light and dark with `browser_emulate_media`. Confirm the
   scheme took effect from the computed background color, not from the request. A product that switches scheme by
   cookie or setting needs that switch applied instead; a product with one scheme is captured once.
4. Take one viewport screenshot per scroll position, scrolling by one viewport height with `browser_evaluate`, until
   the end of the content. A tall full-page image is downscaled before you see it and its details become unreadable;
   use `fullPage` only to see overall proportions. Read text and detail at 1440, and use the widest width to see
   where extra width goes.
5. Pass `filename: .playwright-mcp/r<round>/<width>-<scheme>-<slice>.png`, for example
   `.playwright-mcp/r1/390-dark-02.png`. A bare filename is resolved against the workspace root and lands among the
   repository's files; the tool refuses paths outside the workspace. Check `git check-ignore .playwright-mcp/x`; when
   the directory is not ignored, commit with explicit paths that exclude it.

## Facts to record with each capture

- HTTP status (`browser_network_requests`) and final URL; a redirect to a login page invalidates the capture.
- Console errors and failed requests (`browser_console_messages` at level `error`).
- Horizontal overflow: `document.documentElement.scrollWidth - innerWidth` above 0, and the overflowing element.
- Growth after load: `scrollHeight` right after load versus at capture. Unless the page grows by design (infinite
  scroll), growth usually means an image or embed without `width`/`height` or `aspect-ratio`, which also shifts the
  content under the reader; fix it and capture again.
- The applied color scheme and background color.

## Comparing rounds

Keep each round's captures, named by width, scheme, and slice number. Compare the same width and scheme across rounds,
and attach the same pairs as before and after captures in a pull request.
