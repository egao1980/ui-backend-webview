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
| `ui-backend-webview/tests` | the tests: `cl-repo test --system ui-backend-webview` |

## Modes

`(make-webview-backend &key (mode :helper) (port 0) (open t) debug runtime-directory)`

| Mode | Loop | Shown in | `:capture` |
|------|------|----------|------------|
| `:browser` | a Lisp thread (`ui-run-step`, `ui-run-wait`) | the system browser, opened on the open URL | no |
| `:helper` (default) | a Lisp thread | cl-stack-webview's helper executable in its own process. The helper gets the document URL in its arguments and the one-time token on its standard input | yes |
| `:in-process` | the webview's loop on the thread that called `run-ui` | a webview window in the image | yes |

- `:open` is `t` (show the run), `nil` (open nothing) or a function, called once with the open URL in place of the system browser. The window modes always open their window.
- The server binds `127.0.0.1` only, on port 0 unless `:port` is given. It lives from `backend-start` to `backend-stop`.
- A mode that cannot show the run signals `webview-mode-unavailable` from `backend-start`, before the server starts and before any window opens. Its readers are `webview-error-mode`, `webview-error-reason` (`:not-loaded`, `:library-missing`, `:runtime-missing`, `:helper-failed`, and for a window that `:in-process` could not create `:window-failed`) and `webview-error-cause`. Restarts: `use-browser` (go on in `:browser`), `use-value` with another mode. Unhandled, nothing is left behind.

```lisp
(handler-bind ((stack-ui-webview:webview-mode-unavailable
                 (lambda (condition)
                   (invoke-restart (find-restart 'stack-ui-webview:use-browser condition)))))
  (stack-ui:run-ui program :backend (stack-ui-webview:make-webview-backend)))
```

## What the page is

- **One document.** `(webview-backend-url backend)` is one canvas page: `#ui-0` is the application, and every mounted node is one element `#ui-<handle>` with `data-ui-role` (the agent tree's role) and `data-ui-events` (the event kinds it reports now).
- **One frame per commit.** Each commit that changes the page is one SSE event `commit` whose id is the commit number. It swaps each top-most changed node whole (`hx-swap-oob`). A page that reconnects behind gets one full frame. `(webview-backend-commit backend)` is the number; `(webview-backend-views backend)` counts the open pages.
- **One static script.** `assets/ui-webview.js` reports what the user does, with the fields `(webview-event-payloads)` lists for each kind. There is no inline script and no `eval`: the page runs under `script-src 'self'`.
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
  - `ui-capture` is refused with the reason `:secret` while a secret node is mounted: the picture is of the whole window, with captions and one mark for each letter.
- **Modal surfaces** (0.5.0). An alert, a file chooser and a dialog (not one with `:modal nil`) are `<dialog>` elements that the static script shows with `showModal`.
  - The surface is in view when it mounts and has the focus. What lies behind it cannot be clicked or focused, and its menu shortcuts do not fire. When the surface goes, the focus is back where it was.
  - Escape reports `:on-close` (`:on-cancel` of a file chooser), if the program has it and a dialog's `:dismiss` is not `:none`. The surface stays until the program takes the node away.
  - Several at once: an alert is over a file chooser, that is over a dialog; of equal ones the last in the tree is on top.
  - An alert shows the program's buttons and no other. With none it shows `OK`, which reports `:on-close`. With no title it shows its kind.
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

- **Shortcuts.** A menu item with a shortcut has `aria-keyshortcuts` (#11).
- **Rows on request.** What is scrolled into view and not mounted is asked for with `:on-range`: the rows in view with a page before and a page after, at most 1000.
- **The page is not believed.** A `pick`, `open`, `range`, `drop` or `change` that names a node or row that is not there, that is disabled or read-only, or that the selection mode does not allow is refused, and the run goes on. A gesture that the program's rules refuse is taken back in the page.
- `assets/ui-webview.css` holds the looks that canvas-protocol's theme does not have yet ([canvas-protocol#77](https://github.com/egao1980/canvas-protocol/issues/77)).

**Limits**

- **Drops and the program's own rules.** `ui-dispatch` cannot say which node was dropped ([ui-protocol#108](https://github.com/egao1980/ui-protocol/issues/108)). So a program that has a rule about `(:drop ...)` gets no drop from the page: all are refused, with one warning for a run. Without such a rule drops work, and a node cannot be dropped on itself. Drops by an agent are judged as always.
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
| `CL_STACK_WEBVIEW_WINDOW_TESTS=1` | real `:helper` and `:in-process` windows (not `:in-process` on macOS), `ui-capture`, and the missing-runtime path on Windows |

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
