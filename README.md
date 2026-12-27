# ui-backend-webview

The first backend of `ui-protocol` that shows something. A run's tree becomes canvas HTML, served to one loopback page by rpc-backend-htmx: in the system browser, in a helper window, or in a webview inside the image. Slice U1 of [ui.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#u1-contract-ui-backend-webview-010), which is the contract; the Rove tests in `tests/` are its specification.

```lisp
(asdf:load-system "ui-backend-webview/window")

(stack-ui:run-ui (make-instance 'counter)
                 :backend (stack-ui-webview:make-webview-backend :mode :helper)
                 :agent-access :act)
```

## Systems

| System | Holds |
|--------|-------|
| `ui-backend-webview` | the backend class, every backend generic function, the loopback server, the static script, the `:browser` mode. No native library |
| `ui-backend-webview/window` | the `:helper` and `:in-process` modes and `backend-capture`, on [cl-stack-webview](https://github.com/egao1980/cl-stack-webview). Loading it is what makes the two modes available |
| `ui-backend-webview/layout` | ui-layout's `constrained` container (0.8.0). A program without one does not load ui-layout |
| `ui-backend-webview/tests` | the tests: `cl-repo test --system ui-backend-webview` |

## Modes

`(make-webview-backend &key (mode :helper) (port 0) (open t) debug runtime-directory)`

| Mode | Loop | Shown in | `:capture` |
|------|------|----------|------------|
| `:browser` | a Lisp thread (`ui-run-step`, `ui-run-wait`) | the system browser, opened on the open URL | no |
| `:helper` (default) | a Lisp thread | cl-stack-webview's helper executable in its own process. The helper gets the document URL in its arguments and the one-time token on its standard input | yes |
| `:in-process` | the webview's loop on the thread that called `run-ui` | a webview window in the image | yes |

- **`:in-process` on Linux** (0.8.1): WebKitGTK belongs to the thread that first made a window, as long as the process lives. So the `:in-process` windows of a program belong to one thread: a program that starts a second run does it on that thread, after the first, or uses `:helper`. A run on another thread gets `webview-mode-unavailable` with the reason `:wrong-thread`; `(invoke-restart 'use-value :helper)` shows it in a process of its own. The backend does not move the run to a thread of its own: the program runs on the thread that called `run-ui`, with the bindings it has there. `:helper` has no such limit.
- **Capture** is there where cl-stack-webview has it (`(cl-stack-webview:webview-features)`: Windows, and Linux since its 0.12.0.3). `backend-capabilities` says so.
- `:open` is `t` (show the run), `nil` (open nothing) or a function, called once with the open URL in place of the system browser. The window modes always open their window.
- The server binds `127.0.0.1` only, on port 0 unless `:port` is given. It lives from `backend-start` to `backend-stop`.
- A mode that cannot show the run signals `webview-mode-unavailable` from `backend-start`, before the server starts and before any window opens. Its readers are `webview-error-mode`, `webview-error-reason` (`:not-loaded`, `:library-missing`, `:runtime-missing`, `:helper-failed`, and for a window that `:in-process` could not create `:window-failed` or `:wrong-thread`) and `webview-error-cause`. Restarts: `use-browser` (go on in `:browser`), `use-value` with another mode. Unhandled, nothing is left behind.

```lisp
(handler-bind ((stack-ui-webview:webview-mode-unavailable
                 (lambda (condition)
                   (invoke-restart (find-restart 'stack-ui-webview:use-browser condition)))))
  (stack-ui:run-ui program :backend (stack-ui-webview:make-webview-backend)))
```

## What the page is

- **One document.** `(webview-backend-url backend)` is one canvas page: `#ui-0` is the application, and every mounted node is one element `#ui-<handle>` with `data-ui-role` (the agent tree's role) and `data-ui-events` (the event kinds it reports now).
- **One frame per commit.** Each commit that changes the page is one SSE event `commit` whose id is the commit number. It swaps each top-most changed node whole (`hx-swap-oob`). A page that reconnects behind gets one full frame. `(webview-backend-commit backend)` is the number; `(webview-backend-views backend)` counts the open pages.
- **One static script.** `assets/ui-webview.js` reports what the user does, with the fields `(webview-event-payloads)` lists for each kind. The page also loads htmx, its SSE extension and canvas-protocol's `canvas-keys.js`, which has the rules of key chords. There is no inline script and no `eval`: the page runs under `script-src 'self'`.
- **The gate.** `(webview-open-url backend)` carries a one-time token. It answers once, sets a cookie and redirects to the document. Without the cookie everything is a 403. Treat the open URL as a secret.
- **The open URL in the process list** (0.3.0). With `:open t` in `:browser` mode the system's opener gets the URL as its argument, where every user of the machine can read it. So there it is good for 120 seconds, and its second use, by anybody without the cookie, ends the session: open pages are closed, everything is a 403, and a warning says so. Start the run again then. Somebody faster than your browser has the page until your browser arrives. With `:open nil` or a function the URL is yours to hand on: no time limit, and a second use is refused without ending the session.
- **Echo.** What a user types is not swapped back into the control. An agent's `:change`, `:toggle` or `:select` (`ui-act`) shows in the page as a commit of its own.
- **Read-only fields** (0.4.0). `:read-only t` on an input: a person can focus and copy, not change.
  - Text, number, date and textarea get `readonly`. A checkbox and a select have no such attribute in HTML: they get `aria-readonly`, the script holds the checkbox, and the other options of the select cannot be picked.
  - The program changes the field as before, and every page shows it.
  - A `change` a page sends all the same is dropped. One case is kept: the page did not have the mark yet when the person typed. A form gives the program's own value for such a field, a secret one too, and an empty one where the program gives none (0.4.1). So text typed before the mark and never reported is lost.
- **Secrets.** `:a11y (:secret t)` marks a node and everything below it (0.2.0).
  - The page shows `********` for every text of such a node: labels, titles, cells, pairs, code. The choice of a checkbox, a select or tabs is left out.
  - A field keeps what a person needs to fill it in: caption, placeholder, error, options. A one-line field has `type="password"`; a textarea draws marks for what is typed (`-webkit-text-security`, set by the static script).
  - What is typed goes from the page to the program and never back. So a frame that draws a secret field again shows it empty, and a secret checkbox unchecked.
  - `ui-capture` is refused with the reason `:secret` while a secret node is mounted: the picture is of the whole window, with captions and one mark for each letter. Why the nodes are not covered instead: [#21](https://github.com/egao1980/ui-backend-webview/issues/21).
- **Caret and selection of a text field, for agents** (0.8.0): text inputs and textareas have `:caret` and `:selection` in `ui-tree`, and the actions `:select-text` and `:insert-text`.
  - The places are Lisp characters. The browser counts UTF-16 units; the backend converts.
  - The page itself inserts, into the text that is there. So a letter typed after the agent read the tree is not lost: the program gets one `:change` with both. One undo takes the insert back, and what the person typed before it is a step of its own.
  - The keyboard focus stays where it is, also when that is another field.
  - Before a page has told where its caret is, and when it has closed, the two actions are not offered. With several pages open the last one that told counts.
  - The UI thread waits for the page, usually a few milliseconds. The act is refused (`ui-not-actionable`) with `:unanswered` after 3 seconds, and with `:composing` when an input method is still at work after 2. A page that does the insert after all reports it as a change.
  - Of a secret field an agent gets no caret and no selection. `:insert-text` works.
- **Layout by constraints** (0.8.0): ui-layout's `constrained` container, in the system `ui-backend-webview/layout`.

  ```lisp
  ;; :depends-on ("ui-backend-webview/layout")
  (ui-layout:constrained
   (list (ui:text-input "name" :key "field" :label "Name") (ui:button "Save" :key "save"))
   :key "form"
   :constraints '((= (left "field") 0) (= (top "field") 0)
                  (= (right "field") (- (left "save") 8))
                  (= (right "save") (width :self)) (= (top "save") 0)))
  ```

  - The page measures, Lisp solves, and the rectangles go back without a swap. A constraint's unit is a CSS pixel; edges are on whole pixels, so neighbours neither overlap nor leave a gap.
  - The first container of the only window fills it; elsewhere, and when the window is too small, a container is as high as its contents. In a row it has no width of its own: give it one.
  - A field takes the width it is given and moves nothing while someone types. A `scroll` fills the height it is given. A child is cut at its rectangle.
  - The sizes are view facts of the view `:display` (`ui-layout:layout-fact-name`), so a program can change its layout with the width. Other constraints alone draw nothing again: what is typed or open in the container stays. With several pages open each has its own layout, and the facts are those of the page that measured last.
  - A secret text is measured as the marks the page shows, so neither a place nor a fact tells its length.
  - A layout that cannot hold keeps the last rectangles (a stack when there are none yet) and logs ui-layout's report as a warning, once until a layout holds again.
  - A new width is on screen in about 7 ms, 25 ms at worst, for the two programs of `ui-layout/gallery`, and in about 40 ms for 30 texts of equal width in a row (headless Chrome, Windows).
  - Without the system, a `constrained` container is a stack.
- **Charts** (0.9.0). The chart backend in use draws them. This library loads none: `(asdf:load-system "canvas-backend-svg")` registers one.
  - `backend-capabilities` has its answer as `:charts`: canvas-backend-svg 0.6.0 draws horizontal bars, value labels and value lines. A chart that needs an option the chart backend does not draw is a `ui-unsupported-node` with the restarts `use-placeholder` and `skip-node`. So is every chart when there is no chart backend.
  - `canvas:*chart-backend*` is read on the run's UI thread, where the pages are rendered. A program that binds it does so around `run-ui`.
  - A chart's texts are escaped, and it brings no script and no style. A secret chart is marks.
  - **Before 0.9.0 no chart was drawn**: its place in the page was empty, and nothing said so. The tests now look at the pixels of each kind of chart and of the other elements, light and dark.
- **Drawings** (0.10.0). A `drawing-view` shows its canvas-protocol draw list. Before, it was an empty box and nothing said so. The drawing backend in use draws it. This library loads none: `(asdf:load-system "canvas-backend-svg")` registers one, 0.7.0 or later.
  - Without one, `backend-supports-p` says no and a drawing is a `ui-unsupported-node` with the restarts `use-placeholder` and `skip-node`. `canvas:*drawing-backend*` is read on the run's UI thread, as the one for charts.
  - A list that is not valid, or an operation that cannot be drawn, is a `ui-backend-error` with canvas-protocol's condition as its cause. `continue` leaves the picture as it was.
  - A unit is a CSS pixel. In less room the drawing is cut, not made smaller. Without `:height` it reaches down to the end of what it draws, a stroke with its whole width.
  - An image in a list is named by a string, an asset of canvas-protocol (`canvas:register-asset`). The page loads nothing from elsewhere. Texts are escaped, and a drawing brings no script and no style.
  - A change sends the drawing alone; focus and scroll stay. The same `:draw-version` sends nothing. With canvas-backend-svg, 200 operations are 18 KB and on screen 16 ms after the change, 500 are 46 KB and 36 ms, 2000 are 184 KB and 137 ms (headless Chrome, Windows).
  - Assistive technology gets one image with the `:a11y` label and description. A secret drawing is marks.
  - **Not there yet:** `:on-pointer`, `:on-key` and `:pointer-rate` have no effect ([#47](https://github.com/egao1980/ui-backend-webview/issues/47)). The run warns once when a drawing has such a handler.
- **Modal surfaces** (0.5.0). An alert, a file chooser and a dialog (not one with `:modal nil`) are `<dialog>` elements that the static script shows with `showModal`.
  - The surface is in view when it mounts and has the focus. What lies behind it cannot be clicked or focused, and its menu shortcuts do not fire. When the surface goes, the focus is back where it was.
  - Escape reports `:on-close` (`:on-cancel` of a file chooser), if the program has it and a dialog's `:dismiss` is not `:none`. The surface stays until the program takes the node away.
  - Several at once: an alert is over a file chooser, that is over a dialog; of equal ones the last in the tree is on top.
  - An alert shows the program's buttons and no other. With none it shows `OK`, which reports `:on-close`. With no title it shows its kind.
  - An alert that asks something else begins at its first button (0.10.1, [#41](https://github.com/egao1980/ui-backend-webview/issues/41)): another text, title, kind or button list, or the next question after an answer, also in the same words. What was pressed before the question was on the screen, a key that is held down, and a second answer do nothing. A redraw that changes nothing of the question leaves the choice. When the program keeps an alert after an answer, it can be answered again. Give each question its own `:key`: two questions with equal words and equal handlers, the first answered in another view, are one to a page.
- **Rendered in the page.** Tray, alert, dialog, file chooser and menus have no native form yet. A file chooser is a field of typed paths. Files dropped on the window do not reach the program: `(webview-inject run key-path :drop paths)` reports such a drop, as it reports any event a test wants to fake.

## The vocabulary of ui-protocol 0.8.0 (0.6.0)

Every node is shown; `:tooltip`, `:context-menu`, `:popover` and `:drag-and-drop` are supported. Native HTML comes first, ARIA where HTML has nothing.

| Node | In the page | Keys |
|------|-------------|------|
| heading, separator, progress, link, list, status bar | `h1`-`h6`, `hr`, `<progress>`, `<a>`, `ul`/`ol`, `role="status"` | a link without `:href` is a `role="link"`: Enter |
| slider, switch, radio group | `<input>`: `range`, `checkbox` with `role="switch"`, `radio` in a `<fieldset>` | the browser's own |
| tool bar | `role="toolbar"` | one tab stop, arrows between the buttons. With a field in it, a tab stop for each |
| split | two panes and a `role="separator"` | arrows by 1, with Shift by 10, Home, End |
| list box, tree, table with a selection | `listbox`, `tree`, `grid`. The list has the focus, `aria-activedescendant` names the row | arrows, Home, End, Page Up and Down, a letter. Space toggles, Shift and an arrow extends, Enter activates. In a tree Right opens and goes in, Left closes and goes out |
| combobox | `<input role="combobox">` and its list | typing searches. Down opens, Enter takes, Escape closes |
| menu bar, context menu | `<details>` and `role="menu"` | arrows, Home, End, a letter, Escape. Shift+F10 or the menu key opens a context menu |
| popover, dialog with `:modal nil` | a `popover` at its anchor or in the middle | Escape reports `:on-close`; for a popover, so does a press outside |
| collection | the mounted rows, and one element as high as those that are not | |

- **Shortcuts.** A menu item with a shortcut has `aria-keyshortcuts` (#11). The chords are canvas-protocol's: the script calls its `canvasKeys.chord` and `canvasKeys.resolve` (0.9.1), and the page is tested against its `key-chords.json`: a key can be any one character, with combining marks too (0.8.0).
  - `Mod+s` is Command on an Apple platform and Ctrl elsewhere, decided in the page, which also shows it so (0.8.0). In a `(shortcut "Mod+s" ...)` subscription `Mod` does not work yet ([ui-protocol#59](https://github.com/egao1980/ui-protocol/issues/59)): name both chords.
- **Rows on request.** What is scrolled into view and not mounted is asked for with `:on-range`: the rows in view with a page before and a page after, at most 1000.
- **The page is not believed.** A `pick`, `open`, `range`, `drop` or `change` that names a node or row that is not there, that is disabled or read-only, or that the selection mode does not allow is refused, and the run goes on. A gesture that the program's rules refuse is taken back in the page.
- **Drops and the program's own rules (0.7.0).** A rule about `(:drop ID SOURCE POSITION)` judges a drop in the page: `SOURCE` is the node that was dragged. A node that is gone, or that no page was sent, is no source, and the drop is refused in any program. A node cannot be dropped on itself.
- **The look** is canvas-protocol's `canvas.css` (0.18.0). Before 0.7.0 this library had a sheet of its own. A list fills its container; a text field keeps its width.

**Limits**

- **Busy refuses nothing.** `:busy t` is shown (`aria-busy`) and the node still works, as the contract says. A program that wants it refused gives a rule.
- **Drag and drop has no keys.** Give the program a command that does the same.
- Under a secret node the rows of a combobox, a list, a tree and a table are marks.

## Tests

```sh
cl-repo test --system ui-backend-webview
```

The default suites use a page-like client on the stack's HTTP client and HTML parser. They need no browser and no native library. Two suites are opt-in:

| Variable | Runs |
|----------|------|
| `UI_BACKEND_WEBVIEW_BROWSER_TESTS=1` | the page in headless Chrome or Edge through browser-protocol: the only suite that runs htmx and the static script. Keys, pointer and drag and drop are in `tests/vocabulary-browser.lisp` |
| `CL_STACK_WEBVIEW_WINDOW_TESTS=1` | real `:helper` and `:in-process` windows (not `:in-process` on macOS), `ui-capture`, and the missing-runtime path on Windows. `cl-repo test` does not install what the window system needs: `cl-repo install cl-stack-webview image-protocol image-backend-lisp` first. On Linux they need a display; a virtual one (Xvfb) will do |

## Accessibility (manual check)

What the markup does: controls are canvas's semantic HTML (`<button>`, `<label><input>`, `<select>`, `<form>`, `<details>`, `<table>`). `:a11y :label`, `:description` and `:live` become `aria-label`, `aria-description` and `aria-live` on the node's control. `:hidden` becomes `aria-hidden="true"`. `:merge` gives the node the merged name and hides its children from assistive technology. The tests check these attributes.

What nobody has checked yet: a screen reader. **VoiceOver and Accessibility Inspector (macOS) and NVDA (Windows) have not been run against the gallery. A person has to run them** (brief, open question 1) and fill in this table.

| Gallery program | VoiceOver (macOS) | Accessibility Inspector (macOS) | NVDA (Windows) | Checked by, date | Findings |
|-----------------|-------------------|---------------------------------|----------------|------------------|----------|
| counter | not run | not run | not run | | |
| form | not run | not run | not run | | |
| todo | not run | not run | not run | | |
| browser (tabs, table, details) | not run | not run | not run | | |
| windows (menus, tray, dialog, alert, file chooser) | not run | not run | not run | | |
| clock | not run | not run | not run | | |
| unlabelled | not run | not run | not run | | |
| vocabulary | not run | not run | not run | | |
| selection | not run | not run | not run | | |

For each program, in each mode you can run: every control is reached with the keyboard alone, is announced with its role and name, a change of a `:live` node is announced, and a `:hidden` node is skipped.

## Licence

MIT.
