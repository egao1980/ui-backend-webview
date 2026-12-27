/* ui-webview.js -- the one static script of ui-backend-webview. MIT licence.
 *
 * Served from 'self' by the canvas asset route; evaluates nothing and writes no
 * markup: htmx does every swap. It does twelve things.
 *
 * 1. Reports what the user does. A node is an element with id "ui-<handle>";
 *    its data-ui-events lists the event kinds it reports now. A report is a
 *    POST to the event route (data-ui-event of #ui-0), urlencoded, with
 *    handle, event, commit and exactly the fields the table below gives for
 *    the kind. Reports go out one at a time, in order.
 *      - an element with data-ui-send="<kind>" reports that kind of its node
 *        when clicked (Enter or Space when it is not a button); the fields
 *        come from its data-ui-value and data-ui-index
 *      - typing or picking in an input, select or textarea: "change"
 *      - Enter in an input whose node lists "submit": "submit" with the value
 *      - a form's submit: "submit" with a JSON object of its named fields
 *        (an unchecked checkbox is left out); the page never navigates
 *      - a click on the summary of a <details> node: "toggle"
 *      - the window: "focus" and "resize" for the nodes that list them
 *      - the application (handle 0): "app-appearance", "app-scale", "shortcut"
 * 2. Keeps data-ui-commit of #ui-0 at the id of the last commit frame.
 * 3. Moves the keyboard focus on a "focus" event of the commit stream.
 * 4. Draws marks for what is typed into a textarea[data-ui-secret]: HTML has no
 *    password type for it, and the page's CSP allows no style attribute.
 * 5. Shows a dialog[data-ui-modal] over the page, with showModal: what lies
 *    behind it is inert. The number is its rank; the highest is on top, of
 *    equal ones the last in the document. Escape reports the event kind in
 *    data-ui-dismiss, and it is the program that takes the node away. The
 *    focus goes into a surface that opens and back when it goes, and a swap
 *    does not lose it. An alert whose data-ui-asked is another asks something
 *    else: it begins at its first button, and what was pressed before it was
 *    on the screen, or is held down, does not answer it.
 * 6. Shows a [data-ui-float] (a popover, a dialog that is not modal) with the
 *    Popover API, at the element data-ui-anchor names or in the middle. Escape
 *    reports data-ui-dismiss, and so does a press outside with data-ui-outside.
 *    A right click, the menu key or Shift+F10 on what has data-ui-menu shows
 *    that menu and reports "open" with the node's handle.
 * 7. Moves a cursor through the rows of a [data-ui-rows] and reports what is
 *    done with them, by handle: "pick", "activate", "toggle", "search".
 * 8. Moves the divider of a split ("change"), and lays the panes out.
 * 9. Asks for rows in view that are not mounted ("range").
 * 10. Reports the "drop" of a dragged node, both by handle.
 * 11. Tells what the text fields show and where their caret is, with a POST to
 *    data-ui-text, whenever that changes, before the "change" of what is typed;
 *    and does what a "text" event of the stream asks of one: "select" and
 *    "insert", an agent's. The answer goes the same way, after all reports of
 *    before. The places are UTF-16 units, as everywhere in a browser.
 * 12. Measures a [data-ui-constrained] and what is in it, with a POST to
 *    data-ui-sizes, and puts the children where the "layout" event of the
 *    stream says. One question at a time for a container; what changes
 *    meanwhile is measured after the answer.
 * What it knows of these (cursor, open menu or list, scroll offsets) is view
 * state and outlives a swap; what is selected or open in a tree is the program's.
 */
(function () {
  "use strict";

  /* Event kind -> the fields sent besides handle, event and commit.
     One line, JSON: the system checks it against (webview-event-payloads). */
  const UI_EVENT_PAYLOADS = {"click":[],"change":["value"],"submit":["value"],"toggle":["value"],"select":["index"],"sort":["value"],"page":["value"],"activate":["index"],"choose":["value"],"cancel":[],"close":[],"button":["index"],"pick":["value","mode"],"search":["value"],"range":["start","count"],"open":["value"],"drop":["value","position","child"],"resize":["width","height"],"focus":["value"],"app-appearance":["value"],"app-scale":["value"],"shortcut":["value"]};

  var NODE = "[id^='ui-']";
  var queue = Promise.resolve();
  var pending = 0;                  /* reports the server has not answered yet */

  function app() {
    return document.getElementById("ui-0");
  }

  function element(target) {
    return target && target.nodeType === 1 ? target : null;
  }

  /* The node an element belongs to: the nearest element with a ui id. */
  function nodeOf(el) {
    return el ? el.closest(NODE) : null;
  }

  function handleOf(node) {
    return parseInt(node.id.slice(3), 10);
  }

  function lists(node, kind) {
    var value = node.getAttribute("data-ui-events");
    return value !== null && value.split(/\s+/).indexOf(kind) >= 0;
  }

  function post(handle, kind, fields) {
    var root = app();
    var names = UI_EVENT_PAYLOADS[kind];
    if (!root || !names) {
      return;
    }
    var body = new URLSearchParams();
    body.append("handle", String(handle));
    body.append("event", kind);
    body.append("commit", root.getAttribute("data-ui-commit") || "0");
    for (var i = 0; i < names.length; i++) {
      body.append(names[i], String(fields[names[i]]));
    }
    send(root.getAttribute("data-ui-event"), body);
  }

  /* One request at a time, in order. */
  function send(url, body) {
    pending++;
    queue = queue.then(function () {
      return fetch(url, {
        method: "POST",
        credentials: "same-origin",
        headers: {
          "HX-Request": "true",
          "Content-Type": "application/x-www-form-urlencoded"
        },
        body: body.toString()
      });
    }).catch(function () {}).then(function () { pending--; });
  }

  /* Report KIND for NODE when it lists it. */
  function report(node, kind, fields) {
    if (node && lists(node, kind)) {
      post(handleOf(node), kind, fields || {});
      return true;
    }
    return false;
  }

  function reportAll(kind, fields) {
    var nodes = document.querySelectorAll("[data-ui-events~='" + kind + "']");
    for (var i = 0; i < nodes.length; i++) {
      report(nodes[i], kind, fields);
    }
  }

  /* ---- elements that send: data-ui-send ---- */

  function paths(node) {
    var field = node.querySelector("[data-ui-paths]");
    var lines = field ? field.value.split(/\r?\n/) : [];
    var found = [];
    for (var i = 0; i < lines.length; i++) {
      var line = lines[i].trim();
      if (line.length > 0) {
        found.push(line);
      }
    }
    return found;
  }

  function sendFrom(sender) {
    var node = nodeOf(sender);
    var kind = sender.getAttribute("data-ui-send");
    if (!node || sender.disabled) {
      return false;
    }
    return report(node, kind, {
      value: kind === "choose" ? JSON.stringify(paths(node)) : sender.getAttribute("data-ui-value"),
      index: sender.getAttribute("data-ui-index")
    });
  }

  document.addEventListener("click", function (e) {
    var target = element(e.target);
    if (!target) {
      return;
    }
    if ((target.type === "checkbox" || target.type === "radio") &&
        target.getAttribute("aria-readonly") === "true") {
      /* HTML has readonly for text only */
      e.preventDefault();
      return;
    }
    var sender = target.closest("[data-ui-send]");
    if (sender && unread(sender.closest(ALERT), e)) {
      return;
    }
    if (sender) {
      sendFrom(sender);
      leaveMenu(sender);
      return;
    }
    if (target.matches("[role='combobox']")) {
      if (openCombo === nodeOf(target).id) {
        closeList();
      } else if (!target.readOnly) {
        openList(nodeOf(target));
      }
      return;
    }
    if (clickRow(e, target)) {
      return;
    }
    var summary = target.closest("summary");
    var details = summary ? summary.parentElement : null;
    if (details && details.tagName === "DETAILS" && details.matches(NODE)) {
      /* before the default action flips it */
      report(details, "toggle", { value: !details.open });
    }
  });

  /* ---- controls ---- */

  function formField(el) {
    return el !== null &&
      (el.tagName === "INPUT" || el.tagName === "TEXTAREA" || el.tagName === "SELECT");
  }

  document.addEventListener("input", function (e) {
    var target = element(e.target);
    if (!formField(target) || target.hasAttribute("data-ui-paths")) {
      return;
    }
    if (target.type === "range" && target.getAttribute("aria-readonly") === "true") {
      target.value = target.defaultValue;
      return;
    }
    if (target.matches("[role='combobox']")) {
      report(nodeOf(target), "search", { value: target.value });
      openList(nodeOf(target));
      return;
    }
    if (inserting) {
      return;                       /* told with the answer */
    }
    tellTexts([target]);
    var value = target.type === "checkbox" ? target.checked : target.value;
    report(nodeOf(target), "change", { value: value });
  });

  function fields(form) {
    var object = {};
    for (var i = 0; i < form.elements.length; i++) {
      var el = form.elements[i];
      if (!formField(el) || !el.name || el.disabled) {
        continue;
      }
      if ((el.type === "checkbox" || el.type === "radio") && !el.checked) {
        continue;
      }
      object[el.name] = el.value;
    }
    return object;
  }

  document.addEventListener("submit", function (e) {
    var form = element(e.target);
    e.preventDefault();
    if (form && form.matches(NODE)) {
      report(form, "submit", { value: JSON.stringify(fields(form)) });
    }
  });

  /* ---- keys: Enter in an input, senders that are not buttons, shortcuts ---- */

  /* A chord and what Mod stands for are canvasKeys', of canvas-keys.js, which the
     page loads first. */
  var APPLE = canvasKeys.resolve("Mod+a") === "Meta+a";

  /* The document says what Mod is where the platform is not Apple's. */
  function arrangeShortcuts() {
    if (!APPLE) {
      return;
    }
    all("[data-ui-shortcut^='Mod+']").forEach(function (item) {
      var c = canvasKeys.resolve(item.getAttribute("data-ui-shortcut"));
      var shown = item.querySelector("kbd");
      item.setAttribute("aria-keyshortcuts", c.replace(/^Ctrl[+]/, "Control+"));
      if (shown) {
        shown.textContent = c;
      }
    });
  }

  /* A modal surface stops the shortcuts of what lies behind it. */
  function bound(c) {
    var items = (topModal() || document).querySelectorAll("[data-ui-shortcut]");
    for (var i = 0; i < items.length; i++) {
      if (canvasKeys.resolve(items[i].getAttribute("data-ui-shortcut")) === c && !items[i].disabled) {
        return items[i];
      }
    }
    return null;
  }

  /* Escape closes what was opened last. => true when there was something. */
  function letGo(e, target) {
    if (menu) {
      closeMenu(true);
      return true;
    }
    if (openCombo) {
      closeList();
      return true;
    }
    if (target && menuKey(e, target)) {
      return true;
    }
    var over = topFloat() || topModal();
    if (over) {
      dismiss(over);
    }
    return !!over;
  }

  document.addEventListener("keydown", function (e) {
    if (e.defaultPrevented || e.isComposing) {
      return;
    }
    var target = element(e.target);
    var plain = !e.ctrlKey && !e.altKey && !e.metaKey;
    if (plain && unread(topModal(), e)) {
      e.preventDefault();
      return;
    }
    if (plain && !e.shiftKey && e.key === "Escape" && letGo(e, target)) {
      e.preventDefault();
      return;
    }
    if (target && (menuKey(e, target) || splitKey(e, target) || stripKey(e, target) ||
                   comboKey(e, target) || listKey(e, target))) {
      e.preventDefault();
      return;
    }
    if (plain && target && (e.key === "Enter" || e.key === " ")) {
      if (e.key === "Enter" && target.tagName === "INPUT" && target.type !== "checkbox" &&
          !target.hasAttribute("data-ui-paths")) {
        if (report(nodeOf(target), "submit", { value: target.value })) {
          e.preventDefault();
        }
        return;
      }
      /* the browser clicks a button or a link by itself */
      if (target.hasAttribute("data-ui-send") && !target.matches("button, a[href]")) {
        if (sendFrom(target)) {
          e.preventDefault();
        }
        return;
      }
    }
    var c = canvasKeys.chord(e);
    if (c === null || (plain && !/^F[0-9]+$/.test(e.key))) {
      return;
    }
    var item = bound(c);
    if (item) {
      e.preventDefault();
      sendFrom(item);
    }
    post(0, "shortcut", { value: c });
  });

  /* ---- the window and the application ---- */

  window.addEventListener("focus", function () {
    reportAll("focus", { value: true });
  });

  window.addEventListener("blur", function () {
    reportAll("focus", { value: false });
  });

  var resizing = null;
  window.addEventListener("resize", function () {
    if (resizing !== null) {
      window.clearTimeout(resizing);
    }
    resizing = window.setTimeout(function () {
      resizing = null;
      reportAll("resize", { width: window.innerWidth, height: window.innerHeight });
    }, 150);
  });

  if (window.matchMedia) {
    var dark = window.matchMedia("(prefers-color-scheme: dark)");
    dark.addEventListener("change", function (e) {
      post(0, "app-appearance", { value: e.matches ? "dark" : "light" });
    });
    var watchScale = function () {
      var query = window.matchMedia("(resolution: " + window.devicePixelRatio + "dppx)");
      query.addEventListener("change", function () {
        post(0, "app-scale", { value: window.devicePixelRatio });
        watchScale();
      }, { once: true });
    };
    watchScale();
  }

  /* ---- secrets ---- */

  var secrets = new CSSStyleSheet();
  secrets.replaceSync("textarea[data-ui-secret] { -webkit-text-security: disc; }");
  document.adoptedStyleSheets = document.adoptedStyleSheets.concat(secrets);

  /* ---- the focus: a place in the page that outlives a swap ---- */

  var CONTROLS = "input, select, textarea, button, summary, a[href], [tabindex]";

  function controlsOf(node) {
    var found = node.matches(CONTROLS) ? [node] : [];
    return found.concat(Array.prototype.slice.call(node.querySelectorAll(CONTROLS)));
  }

  /* Where the focus is: the node, which of its controls, and the selection. */
  function focusPlace() {
    var el = document.activeElement;
    var node = el && el !== document.body ? nodeOf(el) : null;
    if (!node) {
      return null;
    }
    return {
      id: node.id,
      index: controlsOf(node).indexOf(el),
      text: formField(el) && el.type !== "checkbox" && el.type !== "radio" ? el.value : null,
      selection: selectionOf(el)
    };
  }

  /* AGAIN: the focus was there before a swap, so nothing scrolls, and what was
     typed since the last report the server answered stays. */
  function focusAt(place, again) {
    var node = place && document.getElementById(place.id);
    if (!node) {
      return;
    }
    var control = controlsOf(node)[place.index] || controlsOf(node)[0] || node;
    control.focus({ preventScroll: again === true });
    if (again && pending > 0 && typeof place.text === "string" && formField(control)) {
      control.value = place.text;
    }
    if (place.selection && document.activeElement === control && selectionOf(control)) {
      select(control, place.selection);
    }
  }

  /* ---- text fields: the caret and the selection ---- */

  /* The selection of the field EL: { start, end, back }, BACK when the caret is at
     the start; null for a control that has none. */
  function selectionOf(el) {
    var start = null;
    try {
      start = el.selectionStart;
    } catch (ignored) { /* as null */ }
    return typeof start !== "number" ? null
      : { start: start, end: el.selectionEnd, back: el.selectionDirection === "backward" };
  }

  /* The nearest place at or before AT that is not inside a character. */
  function boundary(text, at) {
    var place = Math.min(at, text.length);
    return /[\uDC00-\uDFFF]/.test(text.charAt(place)) && /[\uD800-\uDBFF]/.test(text.charAt(place - 1))
      ? place - 1 : place;
  }

  function select(el, selection) {
    el.setSelectionRange(boundary(el.value, selection.start), boundary(el.value, selection.end),
                         selection.back ? "backward" : "forward");
  }

  /* RUN, and leave the keyboard focus where it was: some engines move it with
     the selection. */
  function keepingFocus(run) {
    var was = document.activeElement;
    run();
    if (document.activeElement !== was) {
      if (was && was !== document.body) {
        was.focus({ preventScroll: true });
      } else {
        document.activeElement.blur();
      }
    }
  }

  function textField(el) {
    return formField(el) && el.closest("[data-ui-role='textbox']") !== null && selectionOf(el) !== null;
  }

  function textFields() {
    return all("[data-ui-role='textbox'] input, [data-ui-role='textbox'] textarea").filter(textField);
  }

  var told = new WeakMap();         /* control -> what was told of it last */

  function textState(el) {
    var at = selectionOf(el);
    return [handleOf(nodeOf(el)), el.value, at.back ? at.end : at.start, at.back ? at.start : at.end];
  }

  /* Tell what CONTROLS show, those of which it is news. With ANSWER, [id, action],
     all of them, as the answer. */
  function tellTexts(controls, answer) {
    var root = app();
    var stream = document.querySelector("[data-ui-text]");
    var fields = controls.filter(textField).map(function (el) {
      var state = textState(el);
      var sign = JSON.stringify(state);
      var news = told.get(el) !== sign;
      told.set(el, sign);
      return news || answer ? state : null;
    }).filter(Boolean);
    if (!root || !stream || (fields.length === 0 && !answer)) {
      return;
    }
    var body = new URLSearchParams();
    body.append("page", stream.getAttribute("data-ui-page"));
    body.append("commit", root.getAttribute("data-ui-commit") || "0");
    body.append("fields", JSON.stringify(fields));
    if (answer) {
      body.append("answer", String(answer[0]));
      body.append("action", answer[1]);
    }
    send(stream.getAttribute("data-ui-text"), body);
  }

  document.addEventListener("selectionchange", function (e) {
    var el = element(e.target) || document.activeElement;
    if (!inserting && el && textField(el)) {
      tellTexts([el]);
    }
  });

  /* The places in the fields that a swap replaces; the one with the focus is
     put back with it. */
  var selections = [];

  function keepSelections() {
    selections = textFields().map(function (el) {
      return { el: el, id: nodeOf(el).id, selection: selectionOf(el) };
    });
  }

  function putSelections() {
    keepingFocus(function () {
      selections.forEach(function (kept) {
        var node = kept.el.isConnected ? null : byId(kept.id);
        var el = node && controlsOf(node).filter(textField)[0];
        if (el) {
          select(el, kept.selection);
        }
      });
    });
    selections = [];
  }

  var inserting = false;
  var composing = false;            /* an input method is at work */

  document.addEventListener("compositionstart", function () { composing = true; }, true);
  document.addEventListener("compositionend", function () { composing = false; }, true);

  /* Put TEXT in place of the selection of EL as a paste does: one step of the
     field's own undo. The browser does that for the field with the focus only. */
  function insertText(el, text) {
    inserting = true;
    try {
      keepingFocus(function () {
        var at = selectionOf(el);
        el.focus({ preventScroll: true });
        select(el, at);             /* also ends the step of what was typed before */
        if (document.activeElement !== el ||
            !(text === "" ? at.start === at.end || document.execCommand("delete")
                          : document.execCommand("insertText", false, text))) {
          el.setRangeText(text, at.start, at.end, "end");
        }
        select(el, selectionOf(el));
      });
    } finally {
      inserting = false;
    }
  }

  /* What an agent asks of a text field: [id, "select", handle, anchor, caret] or
     [id, "insert", handle, text]. Not in the middle of a composition, which it
     would break off: it waits for the end of that, but not after UNTIL. */
  function onQuestion(question, until) {
    var node = byId("ui-" + question[2]);
    var el = node && controlsOf(node).filter(textField)[0];
    var insert = question[1] === "insert";
    if (composing && Date.now() < until) {
      window.setTimeout(function () { onQuestion(question, until); }, 30);
      return;
    }
    if (!el || composing || (insert && (el.readOnly || el.disabled))) {
      tellTexts([], question);
      return;
    }
    if (insert) {
      insertText(el, question[3]);
    } else {
      keepingFocus(function () {
        select(el, { start: Math.min(question[3], question[4]), end: Math.max(question[3], question[4]),
                     back: question[4] < question[3] });
      });
    }
    tellTexts([el], question);
  }

  /* ---- modal surfaces ---- */

  /* The surfaces shown, the top one last: { id, element, back }. BACK is the
     place the focus had before the surface took it. */
  var shown = [];

  function topModal() {
    return shown.length > 0 ? shown[shown.length - 1].element : null;
  }

  function dismiss(modal) {
    report(modal, modal.getAttribute("data-ui-dismiss"));
  }

  function wantedModals() {
    var found = Array.prototype.slice.call(document.querySelectorAll("dialog[data-ui-modal]"));
    return found.filter(function (el) {
      return !el.closest("[hidden]");
    }).sort(function (a, b) {
      return Number(a.getAttribute("data-ui-modal")) - Number(b.getAttribute("data-ui-modal"));
    });
  }

  /* What the alerts ask: id -> { asked: its data-ui-asked, at: when it was on the
     screen }. */
  var ALERT = "[role='alertdialog'][data-ui-modal]";
  var questions = {};

  /* PLACE, or where the focus is to go back to, is the first button of an alert
     that asks something else. */
  function askAnew(place) {
    var before = questions;
    questions = {};
    all(ALERT).forEach(function (el) {
      var known = before[el.id];
      var asked = el.getAttribute("data-ui-asked");
      if (known && known.asked === asked) {
        questions[el.id] = known;
        return;
      }
      var question = { asked: asked, at: Infinity };
      questions[el.id] = question;
      var drawn = function () {
        question.at = Math.min(question.at, performance.now());
      };
      /* a timer set in a frame runs after it is painted; a page that is not
         shown has no frames */
      window.requestAnimationFrame(function () { window.setTimeout(drawn, 0); });
      window.setTimeout(drawn, 500);
      if (known) {
        shown.map(function (entry) { return entry.back; }).concat(place).forEach(function (at) {
          if (at && at.id === el.id) {
            at.index = 0;
          }
        });
      }
    });
  }

  /* True when the person did E before the question of the alert EL was on the
     screen, or still holds down the key that answered the last one. */
  function unread(el, e) {
    var question = el && questions[el.id];
    return Boolean(question && e.isTrusted &&
                   (e.timeStamp < question.at || (e.repeat && (e.key === "Enter" || e.key === " "))));
  }

  /* Show the surfaces the document has now. PLACE is where the focus was
     before the document changed. */
  function showModals(place) {
    var wanted = wantedModals();
    var ids = wanted.map(function (el) { return el.id; });
    var back = place;
    var kept = {};
    var order = [];
    var gone = null;
    /* one that went hands its place to the one above it, or gives it back */
    shown.forEach(function (entry) {
      if (ids.indexOf(entry.id) < 0) {
        gone = gone || entry.back;
      } else {
        entry.back = gone || entry.back;
        gone = null;
        kept[entry.id] = entry;
        order.push(entry);
      }
    });
    back = gone || back;
    /* those that stay as they are, from the bottom; the top layer has no order
       but that of opening, so all above are opened again */
    var same = 0;
    while (same < order.length && order[same].element === wanted[same] && wanted[same].open) {
      same++;
    }
    order.slice(same).reverse().forEach(function (entry) {
      if (entry.element.open) {
        entry.element.close();
      }
    });
    shown = wanted.map(function (el) {
      return { id: el.id, element: el, back: kept[el.id] ? kept[el.id].back : null };
    });
    shown.forEach(function (entry, i) {
      var above = shown[i + 1];
      if (!kept[entry.id]) {
        if (above && kept[above.id]) {
          entry.back = above.back;
          above.back = null;
        } else if (!above) {
          entry.back = back;
        }
      }
      if (i >= same) {
        entry.element.showModal();
      }
    });
    var over = showFloats(place);
    arrange();
    var top = topModal();
    if (top && !kept[top.id]) {
      return;                       /* showModal put the focus into the new one */
    }
    if (over.back && !(place && byId(place.id))) {
      back = over.back;             /* it was in a float that went */
    }
    var focused = document.activeElement;
    if (gone || same < shown.length || !focused || focused === document.body) {
      focusAt(back, back === place);
    }
    over.opened.map(firstControl).filter(Boolean).slice(-1).forEach(function (control) {
      control.focus();
    });
  }

  /* The document changed: put back what a swap took away. */
  function settle(place) {
    putSelections();
    askAnew(place);
    showModals(place);
    putOffsets();
    arrangeStrips();
    tellTexts(textFields());
  }

  /* Escape is answered with the keys; these are for the other ways a browser
     has to close a dialog (the back gesture of a phone). */
  document.addEventListener("cancel", function (e) {
    var el = element(e.target);
    if (el && el.matches("dialog[data-ui-modal]")) {
      e.preventDefault();
      dismiss(el);
    }
  }, true);

  document.addEventListener("close", function (e) {
    var el = element(e.target);
    if (el && el.isConnected && !el.open && el === topModal()) {
      dismiss(el);
      settle(focusPlace());
    }
  }, true);

  /* ---- floats: popovers and dialogs that are not modal ---- */

  /* The floats shown, the last opened last: { id, back }. */
  var floats = [];

  function all(selector, within) {
    return Array.prototype.slice.call((within || document).querySelectorAll(selector));
  }

  function byId(id) {
    return id ? document.getElementById(id) : null;
  }

  function isOpen(el) {
    return el.matches(":popover-open");
  }

  /* Put EL under the rectangle RECT, or over it where there is more room. */
  function placeAt(el, rect, wide) {
    var gap = 4;
    el.style.maxHeight = "";
    if (wide) {
      el.style.minWidth = rect.width + "px";
    }
    var below = window.innerHeight - rect.bottom - 2 * gap;
    var above = rect.top - 2 * gap;
    var under = el.offsetHeight <= below || below >= above;
    /* RECT can fill the window: then EL lies over it, and is not squeezed */
    var room = Math.max(Math.min(240, window.innerHeight - 2 * gap), under ? below : above);
    if (el.offsetHeight > room) {
      el.style.maxHeight = room + "px";
    }
    var top = under ? rect.bottom + gap : rect.top - gap - el.offsetHeight;
    var left = Math.min(rect.left, window.innerWidth - el.offsetWidth - gap);
    el.style.top = Math.max(gap, Math.min(top, window.innerHeight - el.offsetHeight - gap)) + "px";
    el.style.left = Math.max(gap, left) + "px";
  }

  function placeFloat(el) {
    var anchor = byId(el.getAttribute("data-ui-anchor"));
    if (anchor) {
      placeAt(el, anchor.getBoundingClientRect(), false);
    }
  }

  function firstControl(el) {
    return controlsOf(el).filter(function (control) {
      return control !== el && !control.disabled && !control.closest("[hidden]");
    })[0] || null;
  }

  /* Show the floats the document has now. A float of the page behind a modal
     surface waits until that has gone. => { opened: [element], back }: BACK is
     where the focus was before a float that went. */
  function showFloats(place) {
    var modal = topModal();
    var before = floats;
    var result = { opened: [], back: null };
    function known(el) {
      return before.filter(function (entry) { return entry.id === el.id; })[0];
    }
    before.forEach(function (entry) {
      if (!byId(entry.id)) {
        result.back = result.back || entry.back;
      }
    });
    var wanted = all("[data-ui-float]").filter(function (el) {
      return !el.closest("[hidden]") && (!modal || modal.contains(el));
    });
    var kept = wanted.filter(known).sort(function (a, b) {
      return before.indexOf(known(a)) - before.indexOf(known(b));
    });
    result.opened = wanted.filter(function (el) { return !known(el); });
    var waiting = before.filter(function (entry) {
      return byId(entry.id) && wanted.indexOf(byId(entry.id)) < 0;
    });
    floats = waiting.concat(kept.concat(result.opened).map(function (el) {
      if (!isOpen(el)) {
        el.showPopover();
      }
      placeFloat(el);
      return known(el) || { id: el.id, back: place };
    }));
    return result;
  }

  /* The float that Escape is for: the last one opened that lets go. */
  function topFloat() {
    for (var i = floats.length - 1; i >= 0; i--) {
      var el = byId(floats[i].id);
      if (el && isOpen(el) && el.hasAttribute("data-ui-dismiss") &&
          (!topModal() || topModal().contains(el))) {
        return el;
      }
    }
    return null;
  }

  /* ---- menus ---- */

  /* The context menu shown: { id, node, rect, back }. */
  var menu = null;

  function menuItems(el) {
    return all("[role^='menuitem']", el).filter(function (item) {
      return !item.disabled && !item.closest("[hidden]") && item.closest("[role='menu']") === el;
    });
  }

  function showMenu(el, rect) {
    el.showPopover();
    placeAt(el, rect, false);
    (menuItems(el)[0] || el).focus();
  }

  function openMenu(node, rect) {
    var el = byId("ui-" + node.getAttribute("data-ui-menu"));
    if (!el || !el.hasAttribute("popover")) {
      return false;
    }
    closeMenu(false);
    menu = { id: el.id, node: node.id, rect: rect, back: focusPlace() };
    report(el, "open", { value: handleOf(node) });
    showMenu(el, rect);
    return true;
  }

  function closeMenu(giveBack) {
    var was = menu;
    menu = null;
    var el = was && byId(was.id);
    if (el && isOpen(el)) {
      el.hidePopover();
    }
    if (was && giveBack) {
      focusAt(was.back);
    }
  }

  /* After a commit: the menu stays while its node and it are there. */
  function keepMenu() {
    var el = menu && byId(menu.id);
    if (menu && (!el || !byId(menu.node))) {
      closeMenu(true);
    } else if (menu && !isOpen(el)) {
      showMenu(el, menu.rect);
    }
  }

  /* The <details> around EL, when that is a menu of a menu bar. */
  function barMenu(el) {
    var details = el.closest("details");
    return details && details.querySelector(":scope > [role='menu']") ? details : null;
  }

  /* Close the menus of the menu bars, but for the one BUT is in. */
  function closeBarMenus(but) {
    all("details[open] > [role='menu']").forEach(function (el) {
      if (!but || !el.parentElement.contains(but)) {
        el.parentElement.open = false;
      }
    });
  }

  /* An item of a menu was used: the menu closes. */
  function leaveMenu(item) {
    var bar = barMenu(item);
    if (menu && byId(menu.id) && byId(menu.id).contains(item)) {
      closeMenu(true);
    } else if (bar && bar.open && item.closest("[role='menu']")) {
      bar.open = false;
      bar.querySelector("summary").focus();
    }
  }

  document.addEventListener("contextmenu", function (e) {
    var target = element(e.target);
    if (!target || target.closest("[role='menu']")) {
      return;
    }
    var row = e.button === 2 ? null : cursorRow(target);
    var node = (row || target).closest("[data-ui-menu]");
    var at = e.button === 2
      ? { left: e.clientX, top: e.clientY, bottom: e.clientY, width: 0 }
      : (row || target).getBoundingClientRect();
    if (node && openMenu(node, at)) {
      e.preventDefault();
    }
  });

  /* The item BY places after FROM, round the end; an end when FROM is none. */
  function step(items, from, by) {
    var at = items.indexOf(from);
    return at < 0 ? items[by > 0 ? 0 : items.length - 1]
      : items[(at + by + items.length) % items.length];
  }

  function startsWith(el, text) {
    return el.textContent.trim().toLowerCase().indexOf(text.toLowerCase()) === 0;
  }

  /* The keys of a menu and of a menu bar. => true when E was one. */
  function menuKey(e, target) {
    var el = target.closest("[role='menu']");
    var bar = barMenu(target);
    var items = el ? menuItems(el) : [];
    var next = null;
    if (e.ctrlKey || e.altKey || e.metaKey || !(el || (bar && target.tagName === "SUMMARY"))) {
      return false;
    }
    if (e.key === "Tab" && menu && el) {
      closeMenu(true);
      return true;
    }
    if (e.key === "Escape" && bar && bar.open) {
      bar.open = false;
      next = bar.querySelector("summary");
    } else if (!el && e.key === "ArrowDown") {
      bar.open = true;
      next = menuItems(bar.querySelector(":scope > [role='menu']"))[0];
    } else if (bar && (e.key === "ArrowLeft" || e.key === "ArrowRight")) {
      var titles = all("details > summary", bar.parentElement).filter(barMenu);
      next = step(titles, bar.querySelector("summary"), e.key === "ArrowRight" ? 1 : -1);
      if (bar.open && next.parentElement !== bar) {
        bar.open = false;
        next.parentElement.open = true;
      }
    } else if (el && e.key === "ArrowDown") {
      next = step(items, target, 1);
    } else if (el && e.key === "ArrowUp") {
      next = step(items, target, -1);
    } else if (el && e.key === "Home") {
      next = items[0];
    } else if (el && e.key === "End") {
      next = items[items.length - 1];
    } else if (el && e.key.length === 1 && e.key !== " ") {
      next = items.slice(items.indexOf(target) + 1).concat(items).filter(function (item) {
        return startsWith(item, e.key);
      })[0];
    }
    if (next) {
      next.focus();
    }
    return !!next;
  }

  /* ---- one tab stop, and arrows between: tabs and tool bars ---- */

  var STRIPS = "[role='tablist'], [role='toolbar']";

  /* What floats over a strip is not in it. */
  function ofStrip(strip, el) {
    var over = el.closest("[popover], dialog");
    return !over || !strip.contains(over);
  }

  function stripItems(strip) {
    return all("button, a[href], [role='link']", strip).filter(function (el) {
      return !el.disabled && !el.closest("[hidden]") && ofStrip(strip, el);
    });
  }

  /* A tool bar with a field in it keeps a tab stop for each: the arrows are the
     field's. */
  function roving(strip) {
    return !all("input, select, textarea, [data-ui-rows]", strip).some(function (el) {
      return ofStrip(strip, el);
    });
  }

  function arrangeStrips() {
    all(STRIPS).filter(roving).forEach(function (strip) {
      var items = stripItems(strip);
      var stop = items.filter(function (el) {
        return el === document.activeElement;
      })[0] || items.filter(function (el) {
        return el.getAttribute("aria-selected") === "true";
      })[0] || items[0];
      items.forEach(function (el) { el.tabIndex = el === stop ? 0 : -1; });
    });
  }

  function stripKey(e, target) {
    var strip = target.closest(STRIPS);
    var items = strip && roving(strip) ? stripItems(strip) : [];
    if (items.indexOf(target) < 0 || e.ctrlKey || e.altKey || e.metaKey) {
      return false;
    }
    var down = strip.getAttribute("aria-orientation") === "vertical";
    var next = e.key === (down ? "ArrowDown" : "ArrowRight") ? step(items, target, 1)
      : e.key === (down ? "ArrowUp" : "ArrowLeft") ? step(items, target, -1)
      : e.key === "Home" ? items[0]
      : e.key === "End" ? items[items.length - 1] : null;
    if (next) {
      next.focus();
      arrangeStrips();
    }
    return !!next;
  }

  /* ---- lists of rows: listbox, tree, table, the list of a combobox ----
     The list keeps the focus (for a combobox, its input does); the row the keys
     are at is the cursor, told with aria-activedescendant. What is selected is
     the program's: the page reports "pick" with the rows of the gesture. */

  var ROWS = "[role='option'], [role='treeitem'], tr[data-ui-index]";
  var cursors = {};                 /* list id -> row id */
  var starts = {};                  /* list id -> the row a Shift gesture starts at */
  var typed = { text: "", at: 0 };
  var openCombo = null;             /* the node id of the combobox whose list shows */

  function rowsOf(list) {
    return all(ROWS, list).filter(function (row) {
      return row.closest("[data-ui-rows]") === list && !row.closest("[hidden]");
    });
  }

  function rowNumber(row) {
    return row.hasAttribute("data-ui-index") ? Number(row.getAttribute("data-ui-index")) : handleOf(row);
  }

  function rowOff(row) {
    return row.getAttribute("aria-disabled") === "true";
  }

  /* The element that has the focus for LIST. */
  function holder(list) {
    return list.hasAttribute("popover") ? nodeOf(list).querySelector("[role='combobox']") : list;
  }

  function cursorOf(list) {
    var row = byId(cursors[list.id]);
    if (!row || !list.contains(row)) {
      return null;
    }
    /* a row in an item that was closed: the item */
    for (var off = row.closest("[hidden]"); row && off; off = row && row.closest("[hidden]")) {
      row = list.contains(off) ? off.closest(ROWS) : null;
    }
    return row;
  }

  function setCursor(list, row, scroll) {
    all("[data-active]", list).forEach(function (el) {
      if (el !== row) {
        el.removeAttribute("data-active");
      }
    });
    if (!row) {
      delete cursors[list.id];
      holder(list).removeAttribute("aria-activedescendant");
      return;
    }
    cursors[list.id] = row.id;
    row.setAttribute("data-active", "");
    holder(list).setAttribute("aria-activedescendant", row.id);
    if (scroll) {
      (row.querySelector(":scope > [data-row]") || row).scrollIntoView({ block: "nearest" });
    }
  }

  /* The row of the cursor of the list that has the focus at TARGET. */
  function cursorRow(target) {
    return target.matches("[data-ui-rows]") ? cursorOf(target) : null;
  }

  function arrangeLists() {
    all("[data-ui-rows]").forEach(function (list) {
      var row = cursorOf(list);
      if (row) {
        setCursor(list, row, false);
      }
    });
  }

  function pick(list, rows, mode) {
    return report(nodeOf(list), "pick", { value: JSON.stringify(rows.map(rowNumber)), mode: mode });
  }

  function activate(list, row) {
    return report(nodeOf(list), "activate", { index: rowNumber(row) });
  }

  /* A gesture on ROW: "one", "toggle" or "extend". */
  function choose(list, row, gesture) {
    var mode = list.getAttribute("data-ui-select");
    if (rowOff(row)) {
      return;
    }
    if (list.hasAttribute("popover")) {
      pick(list, [row], "set");
      closeList();
    } else if (mode === "none") {
      activate(list, row);
    } else if (mode === "multiple" && gesture === "extend") {
      var rows = rowsOf(list);
      var from = rows.indexOf(byId(starts[list.id]) || row);
      var to = rows.indexOf(row);
      pick(list, rows.slice(Math.min(from, to), Math.max(from, to) + 1).filter(function (r) {
        return !rowOff(r);
      }), "set");
    } else {
      starts[list.id] = row.id;
      pick(list, [row], mode === "multiple" && gesture === "toggle" ? "toggle" : "set");
    }
  }

  function toggleRow(row, open) {
    if (row.hasAttribute("aria-expanded") && !rowOff(row) &&
        (row.getAttribute("aria-expanded") === "true") !== open) {
      report(row, "toggle", { value: open });
    }
  }

  function clickRow(e, target) {
    var row = target.closest(ROWS);
    var list = row ? row.closest("[data-ui-rows]") : null;
    var control = target.closest(CONTROLS);
    if (!list || (control && control !== row && row.contains(control))) {
      return false;
    }
    if (target.closest("[data-marker]")) {
      toggleRow(row, row.getAttribute("aria-expanded") !== "true");
      return true;
    }
    setCursor(list, row, false);
    choose(list, row, e.shiftKey ? "extend" : e.ctrlKey || e.metaKey ? "toggle" : "one");
    return true;
  }

  document.addEventListener("dblclick", function (e) {
    var target = element(e.target);
    var row = target ? target.closest(ROWS) : null;
    var list = row ? row.closest("[data-ui-rows]") : null;
    if (list && !rowOff(row) && list.getAttribute("data-ui-select") !== "none" &&
        !target.closest("[data-marker]")) {
      activate(list, row);
    }
  });

  /* Right opens an item, then goes in; Left closes it, then goes out. */
  function treeKey(e, rows, row) {
    var open = row.getAttribute("aria-expanded") === "true";
    if (e.key === "ArrowRight") {
      if (!open) {
        toggleRow(row, true);
        return null;
      }
      var inner = rows[rows.indexOf(row) + 1];
      return inner && row.contains(inner) ? inner : null;
    }
    if (open) {
      toggleRow(row, false);
      return null;
    }
    return row.parentElement.closest("[role='treeitem']");
  }

  /* The row that starts with what is typed now. */
  function typedRow(e, rows, at) {
    var now = Date.now();
    typed = { text: now - typed.at < 500 ? typed.text + e.key : e.key, at: now };
    var from = typed.text.length > 1 ? Math.max(at, 0) : at + 1;
    return rows.slice(from).concat(rows.slice(0, from)).filter(function (row) {
      return startsWith(row.querySelector(":scope > [data-row]") || row, typed.text);
    })[0] || null;
  }

  /* The keys of a list that has the focus. => true when E was one. */
  function listKey(e, list) {
    var rows = list.matches("[data-ui-rows]") ? rowsOf(list) : [];
    var multiple = list.getAttribute("data-ui-select") === "multiple";
    if (rows.length === 0 || e.altKey) {
      return false;
    }
    if (e.ctrlKey || e.metaKey) {
      if (multiple && e.key.toLowerCase() === "a") {
        pick(list, rows.filter(function (row) { return !rowOff(row); }), "set");
        return true;
      }
      return false;
    }
    var row = cursorOf(list);
    var at = rows.indexOf(row);
    var last = rows.length - 1;
    var places = { ArrowDown: at + 1, ArrowUp: at - 1, Home: 0, End: last, PageDown: at + 10, PageUp: at - 10 };
    var next = null;
    if (places.hasOwnProperty(e.key)) {
      next = rows[Math.max(0, Math.min(last, places[e.key]))];
    } else if (row && row.getAttribute("role") === "treeitem" &&
               (e.key === "ArrowLeft" || e.key === "ArrowRight")) {
      next = treeKey(e, rows, row);
    } else if (row && e.key === "Enter") {
      if (!activate(list, row)) {
        choose(list, row, "one");
      }
    } else if (row && e.key === " ") {
      choose(list, row, e.shiftKey ? "extend" : "toggle");
    } else if (e.key.length === 1) {
      next = typedRow(e, rows, at);
    } else {
      return false;
    }
    if (next) {
      setCursor(list, next, true);
      if (e.shiftKey && multiple && e.key.length > 1) {
        starts[list.id] = starts[list.id] || (row || next).id;
        choose(list, next, "extend");
      } else {
        starts[list.id] = next.id;
      }
    }
    return true;
  }

  document.addEventListener("focusin", function (e) {
    var list = element(e.target);
    if (list && list.matches("[data-ui-rows]") && !cursorOf(list)) {
      var rows = rowsOf(list);
      setCursor(list, rows.filter(function (row) {
        return row.getAttribute("aria-selected") === "true";
      })[0] || rows[0] || null, false);
    }
  });

  /* ---- the list of a combobox ---- */

  function comboList(node) {
    return node.querySelector("[data-ui-rows]");
  }

  /* Show the list of OPENCOMBO as it is now; one without rows is not shown. */
  function showList() {
    var node = byId(openCombo);
    var input = node ? node.querySelector("[role='combobox']") : null;
    if (!input || input.disabled || node.closest("[hidden]")) {
      openCombo = null;
      return;
    }
    var list = comboList(node);
    var any = rowsOf(list).length > 0;
    if (any && !isOpen(list)) {
      list.showPopover();
    } else if (!any && isOpen(list)) {
      list.hidePopover();
    }
    input.setAttribute("aria-expanded", any ? "true" : "false");
    if (any) {
      placeAt(list, input.getBoundingClientRect(), true);
    }
  }

  function openList(node) {
    if (openCombo !== node.id) {
      closeList();
      openCombo = node.id;
    }
    showList();
    askSoon();
  }

  function closeList() {
    var node = byId(openCombo);
    openCombo = null;
    if (node) {
      var list = comboList(node);
      if (isOpen(list)) {
        list.hidePopover();
      }
      setCursor(list, null, false);
      holder(list).setAttribute("aria-expanded", "false");
    }
  }

  function comboKey(e, target) {
    if (!target.matches("[role='combobox']") || target.readOnly || e.ctrlKey || e.metaKey) {
      return false;
    }
    var node = nodeOf(target);
    var list = comboList(node);
    var row = cursorOf(list);
    var open = openCombo === node.id;
    if (e.key === "ArrowUp" && e.altKey) {
      closeList();
      return true;
    }
    if (e.key === "ArrowDown" || e.key === "ArrowUp") {
      openList(node);
      if (rowsOf(list).length > 0 && !e.altKey) {
        setCursor(list, step(rowsOf(list), row, e.key === "ArrowDown" ? 1 : -1), true);
      }
      return true;
    }
    if (e.key === "Enter" && open && row) {
      choose(list, row, "one");
      return true;
    }
    if (e.key === "Tab") {
      closeList();
    }
    return false;
  }

  /* The input keeps the focus while a row of its list is pressed. */
  document.addEventListener("mousedown", function (e) {
    var target = element(e.target);
    if (target && target.closest("[data-ui-rows][popover]")) {
      e.preventDefault();
    }
  });

  /* ---- a press outside what is open ---- */

  document.addEventListener("pointerdown", function (e) {
    var target = element(e.target);
    if (!target) {
      return;
    }
    if (menu && !byId(menu.id).contains(target)) {
      closeMenu(false);
      return;
    }
    closeBarMenus(target);
    if (openCombo && !byId(openCombo).contains(target)) {
      closeList();
    }
    var el = topFloat();
    if (!el || !el.hasAttribute("data-ui-outside") || el.contains(target)) {
      return;
    }
    /* what is shown over the float is not outside it; its anchor's own button
       says what a press on it does */
    var over = target.closest("[popover], dialog");
    var anchor = byId(el.getAttribute("data-ui-anchor"));
    if ((over && !over.contains(el)) || (anchor && !anchor.contains(el) && anchor.contains(target))) {
      return;
    }
    dismiss(el);
  }, true);

  /* ---- the divider of a split ---- */

  var dragged = null;               /* the id of the split whose divider moves */

  function applySplit(split) {
    var at = Number(split.getAttribute("data-position"));
    var panes = all(":scope > [data-pane]", split);
    if (split.getAttribute("data-split") === "vertical" && !split.style.height) {
      split.style.height = split.offsetHeight + "px";
    }
    panes.forEach(function (pane, i) {
      pane.style.flex = (i === 0 ? at : 100 - at) + " 1 0px";
      pane.style.minHeight = "0";
    });
  }

  function moveSplit(split, position) {
    var at = Math.max(1, Math.min(99, Math.round(position)));
    split.setAttribute("data-position", at);
    split.querySelector(":scope > [role='separator']").setAttribute("aria-valuenow", at);
    applySplit(split);
  }

  function reportSplit(split) {
    report(split, "change", { value: split.getAttribute("data-position") });
  }

  function splitOf(target) {
    return target.matches("[data-split] > [role='separator']") ? target.parentElement : null;
  }

  function splitKey(e, target) {
    var split = splitOf(target);
    if (!split || e.ctrlKey || e.altKey || e.metaKey) {
      return false;
    }
    var down = split.getAttribute("data-split") === "vertical";
    var at = Number(split.getAttribute("data-position"));
    var by = e.shiftKey ? 10 : 1;
    var to = e.key === (down ? "ArrowDown" : "ArrowRight") ? at + by
      : e.key === (down ? "ArrowUp" : "ArrowLeft") ? at - by
      : e.key === "Home" ? 1 : e.key === "End" ? 99 : null;
    if (to === null) {
      return false;
    }
    moveSplit(split, to);
    reportSplit(split);
    return true;
  }

  document.addEventListener("pointerdown", function (e) {
    var target = element(e.target);
    var split = target && e.button === 0 ? splitOf(target) : null;
    if (split) {
      dragged = split.id;
      target.focus();
      e.preventDefault();
    }
  });

  document.addEventListener("pointermove", function (e) {
    var split = byId(dragged);
    if (split) {
      var r = split.getBoundingClientRect();
      moveSplit(split, split.getAttribute("data-split") === "vertical"
        ? 100 * (e.clientY - r.top) / r.height
        : 100 * (e.clientX - r.left) / r.width);
    }
  });

  document.addEventListener("pointerup", function () {
    var split = byId(dragged);
    dragged = null;
    if (split) {
      reportSplit(split);
    }
  });

  document.addEventListener("pointercancel", function () { dragged = null; });

  /* ---- rows that are not mounted ----
     An element with data-ui-space stands for that many rows, from data-ui-from
     on. A list whose rows in view include one asks for the rows in view, with a
     page before and a page after, and not again until its rows change. */

  var asked = {};                   /* node id -> what was asked, and of what rows */
  var asking = null;

  function rowHeight(list) {
    var rows = all(":scope > [data-ui-pos]", list);
    var sum = 0;                    /* from the top of a row to that of the next, gap and all */
    var count = 0;
    rows.slice(1).forEach(function (row, i) {
      if (row.previousElementSibling === rows[i]) {
        sum += row.getBoundingClientRect().top - rows[i].getBoundingClientRect().top;
        count++;
      }
    });
    return sum > 0 ? sum / count : (rows[0] && rows[0].offsetHeight) || 28;
  }

  /* The part of the window through which what is in EL is seen: [top, bottom]. */
  function seen(el) {
    var top = 0;
    var bottom = window.innerHeight;
    for (var p = el; p && p !== document.body; p = p.parentElement) {
      if (getComputedStyle(p).overflowY !== "visible") {
        var r = p.getBoundingClientRect();
        top = Math.max(top, r.top);
        bottom = Math.min(bottom, r.bottom);
      }
    }
    return [top, bottom];
  }

  /* The rows of LIST in view: { first, last, missing }, or null for none. */
  function inView(list) {
    var height = rowHeight(list);
    var view = seen(list);
    var found = null;
    all(":scope > [data-ui-pos], :scope > [data-ui-space]", list).forEach(function (el) {
      var r = el.getBoundingClientRect();
      var top = Math.max(r.top, view[0]);
      var bottom = Math.min(r.bottom, view[1]);
      if (bottom - top < 1) {
        return;
      }
      var space = el.hasAttribute("data-ui-space");
      var from = Number(el.getAttribute(space ? "data-ui-from" : "data-ui-pos"));
      var end = space ? from + Number(el.getAttribute("data-ui-space")) - 1 : from;
      var first = space ? from + Math.floor((top - r.top) / height) : from;
      var last = space ? Math.min(end, from + Math.floor((bottom - r.top - 1) / height)) : from;
      found = found || { first: first, last: last, missing: false };
      found.first = Math.min(found.first, first);
      found.last = Math.max(found.last, last);
      found.missing = found.missing || space;
    });
    return found && found.missing ? found : null;
  }

  function askRows() {
    asking = null;
    all("[data-ui-range]").forEach(function (list) {
      var view = list.offsetHeight > 0 ? inView(list) : null;
      if (!view) {
        return;
      }
      var node = nodeOf(list);
      var page = view.last - view.first + 1;
      var start = Math.max(0, view.first - page);
      var count = Math.min(view.last + page + 1, Number(list.getAttribute("data-ui-range"))) - start;
      var sign = [start, count].concat(all(":scope > [data-ui-space]", list).map(function (el) {
        return el.getAttribute("data-ui-from") + "+" + el.getAttribute("data-ui-space");
      })).join(" ");
      if (asked[node.id] !== sign && report(node, "range", { start: start, count: count })) {
        asked[node.id] = sign;
      }
    });
  }

  function askSoon() {
    if (asking !== null) {
      window.clearTimeout(asking);
    }
    asking = document.querySelector("[data-ui-range]") ? window.setTimeout(askRows, 125) : null;
  }

  function arrangeSpace() {
    all("[data-ui-range]").forEach(function (list) {
      var height = rowHeight(list);
      all(":scope > [data-ui-space]", list).forEach(function (el) {
        el.style.height = Math.min(8000000, Number(el.getAttribute("data-ui-space")) * height) + "px";
      });
    });
    askSoon();
  }

  /* ---- containers laid out by constraints ---- */

  var BOX = "[data-ui-constrained]";
  /* container id -> { el, needed, height, places, asked, waiting, again, rounds };
     PLACES: child id -> [left, top, width, height], null for a stack. */
  var boxes = {};
  var widths = new WeakMap();       /* child -> its natural and least width */

  /* The children that take part: not what is hidden or lies over the page. */
  function inBox(el) {
    return Array.prototype.filter.call(el.children, function (child) {
      return child.matches(NODE) && !child.hidden && !child.matches("dialog, [popover]");
    });
  }

  /* A field: as wide as it is given, and what is typed in it moves nothing. */
  function fieldsOf(child) {
    return child.matches("label") ? Array.prototype.slice.call(child.querySelectorAll(
      "input:not([type='checkbox']):not([type='radio']), textarea, select")) : [];
  }

  function setStyle(el, style) {
    Object.keys(style).forEach(function (name) { el.style[name] = style[name]; });
  }

  var LOOSE = { position: "", left: "", top: "", width: "", height: "", margin: "",
                boxSizing: "", maxHeight: "", maxWidth: "", overflow: "" };

  /* Whether EL gets its rectangle from the container it is in. */
  function inPlace(el) {
    var outer = el.parentElement && el.parentElement.closest(NODE);
    var box = outer && outer.matches(BOX) && boxes[outer.id];
    return !!(box && box.places && box.places[el.id]);
  }

  function placeBox(el, box) {
    if (!box.places) {
      inBox(el).forEach(function (child) {
        setStyle(child, LOOSE);
        fieldsOf(child).forEach(function (field) { setStyle(field, { width: "", maxWidth: "" }); });
      });
      setStyle(el, { position: "", height: inPlace(el) ? el.style.height : "" });
      return;
    }
    if (!inPlace(el)) {
      setStyle(el, { position: "relative", height: box.height + "px" });
    }
    inBox(el).forEach(function (child) {
      var place = box.places[child.id];
      if (place) {
        setStyle(child, { position: "absolute", left: place[0] + "px", top: place[1] + "px",
                          width: place[2] + "px", height: place[3] + "px", margin: "0",
                          boxSizing: "border-box", maxHeight: "none", maxWidth: "none" });
        fieldsOf(child).forEach(function (field) {
          setStyle(field, { width: "100%", maxWidth: "none", boxSizing: "border-box" });
        });
        if (!child.matches(SCROLLED) && !child.matches(BOX)) {
          child.style.overflow = "clip";
          child.style.overflowClipMargin = "4px";       /* the ring of the focus */
        }
      }
    });
  }

  /* After a commit: elements that are new get their places back. */
  function arrangeBoxes() {
    widths = new WeakMap();
    all(BOX).forEach(function (el) {
      if (boxes[el.id]) {
        boxes[el.id].rounds = 0;
        placeBox(el, boxes[el.id]);
      }
    });
    askSizes();
  }

  /* What there is below EL, a container in the only window: its height when the
     window is to be filled; 0 for one that is as high as its contents. */
  function heightLeft(el) {
    var outer = el.parentElement.closest(NODE);
    if (!outer || outer.getAttribute("data-ui-role") !== "window" || outer.matches("dialog, [popover]") ||
        all("[data-ui-role='window']").length !== 1 ||
        all(BOX, outer).filter(function (box) { return box.parentElement.closest(NODE) === outer; })[0] !== el) {
      return 0;
    }
    var below = outer.getBoundingClientRect().bottom - el.getBoundingClientRect().bottom;
    for (var up = outer; up && up !== document.documentElement; up = up.parentElement) {
      var style = window.getComputedStyle(up);
      below += parseFloat(style.marginBottom) || 0;
      if (up !== outer) {
        below += (parseFloat(style.paddingBottom) || 0) + (parseFloat(style.borderBottomWidth) || 0);
      }
    }
    var top = el.getBoundingClientRect().top + window.scrollY;
    return Math.max(0, Math.floor(document.documentElement.clientHeight - top - below));
  }

  /* [handle, natural width, least width, height] of each child of EL, WIDTH wide.
     The widths do not change with the container's. */
  function sizesOf(el, box, width) {
    var children = inBox(el);
    var offsets = all(SCROLLED, el).filter(function (e) { return e.scrollTop > 0 || e.scrollLeft > 0; })
      .map(function (e) { return { el: e, left: e.scrollLeft, top: e.scrollTop }; });
    var unknown = children.filter(function (child) { return !widths.has(child) && !child.matches(BOX); });
    children.forEach(function (child) {
      if (!child.matches(BOX)) {
        setStyle(child, { position: "absolute", height: "auto", margin: "0", boxSizing: "border-box",
                          maxHeight: "", maxWidth: "none" });
      }
    });
    if (unknown.length > 0) {
      unknown.forEach(function (child) {
        child.style.width = "max-content";
        fieldsOf(child).forEach(function (field) { field.style.width = "4em"; });
      });
      var natural = unknown.map(function (child) { return Math.ceil(child.getBoundingClientRect().width); });
      unknown.forEach(function (child) { child.style.width = "min-content"; });
      var least = unknown.map(function (child) { return Math.ceil(child.getBoundingClientRect().width); });
      unknown.forEach(function (child, i) {
        widths.set(child, [fieldsOf(child).length > 0 ? null : natural[i], Math.min(least[i], natural[i])]);
        fieldsOf(child).forEach(function (field) { field.style.width = "100%"; });
      });
    }
    children.forEach(function (child) {
      var place = box.places && box.places[child.id];
      if (!child.matches(BOX)) {
        child.style.width = place ? place[2] + "px" : Math.min(width, widths.get(child)[0] || width) + "px";
      }
    });
    var sizes = children.map(function (child) {
      var inner = boxes[child.id];
      return child.matches(BOX)
        ? [handleOf(child), null, (inner && inner.least) || 0, (inner && inner.needed) || 0]
        : [handleOf(child)].concat(widths.get(child), Math.ceil(child.getBoundingClientRect().height));
    });
    placeBox(el, box);
    offsets.forEach(function (kept) {
      kept.el.scrollLeft = kept.left;
      kept.el.scrollTop = kept.top;
    });
    return sizes;
  }

  function askSizes() {
    var stream = document.querySelector("[data-ui-sizes]");
    if (!stream) {
      return;
    }
    /* the inner ones first: the outer one asks for their sizes */
    all(BOX).reverse().forEach(function (el) {
      var box = boxes[el.id] || (boxes[el.id] = { el: null, needed: 0, height: 0, places: null, rounds: 0 });
      if (el.clientWidth === 0) {
        return;                     /* not shown now */
      }
      if (box.waiting) {
        box.again = true;
        return;
      }
      var given = inPlace(el);
      var height = given ? el.clientHeight : heightLeft(el);
      if (!given && box.places && box.needed <= height) {
        el.style.height = "0";      /* it will fit: no scroll bar takes from the width */
      }
      var width = el.clientWidth;
      var sizes = sizesOf(el, box, width);
      var question = JSON.stringify([width, height, given, sizes]);
      if (el === box.el && question === box.asked) {
        return;
      }
      if (el === box.el && width === box.width && ++box.rounds > 8) {
        return;                     /* a height that never settles */
      }
      if (width !== box.width) {
        box.rounds = 0;
      }
      box.el = el;
      box.asked = question;
      box.width = width;
      box.least = Math.max.apply(null, [0].concat(sizes.map(function (size) { return size[2]; })));
      box.waiting = window.setTimeout(function () {     /* the stream broke off */
        box.waiting = null;
        box.asked = null;
        askSizes();
      }, 2000);
      var body = new URLSearchParams();
      body.append("page", stream.getAttribute("data-ui-page"));
      body.append("handle", String(handleOf(el)));
      body.append("width", String(width));
      body.append("height", String(height));
      body.append("given", given ? "1" : "0");
      body.append("sizes", JSON.stringify(sizes));
      fetch(stream.getAttribute("data-ui-sizes"), {
        method: "POST",
        credentials: "same-origin",
        headers: { "HX-Request": "true", "Content-Type": "application/x-www-form-urlencoded" },
        body: body.toString()
      }).catch(function () {});
    });
    all(BOX).forEach(function (el) { boxObserver.observe(el); });
  }

  /* [handle, height needed, height, [[handle, left, top, width, height], ...]] */
  function onLayout(answer) {
    var id = "ui-" + answer[0];
    var box = boxes[id];
    var el = byId(id);
    if (!box) {
      return;
    }
    window.clearTimeout(box.waiting);
    box.waiting = null;
    box.needed = answer[1];
    box.height = answer[2];
    box.places = null;
    if (answer[3].length > 0) {
      box.places = {};
      answer[3].forEach(function (place) { box.places["ui-" + place[0]] = place.slice(1); });
    }
    if (el) {
      placeBox(el, box);
      moved({ type: "layout" });
    }
    askSizes();
  }

  var boxObserver = new ResizeObserver(function () { askSizes(); });
  window.addEventListener("resize", askSizes);
  document.addEventListener("load", function () { widths = new WeakMap(); askSizes(); }, true);
  document.addEventListener("toggle", function () { widths = new WeakMap(); askSizes(); }, true);
  if (document.fonts) {
    document.fonts.ready.then(function () { widths = new WeakMap(); askSizes(); });
  }

  /* ---- drag and drop ---- */

  var source = null;                /* the id of the node being dragged */
  var landing = null;               /* { node, child, position, mark } */

  function clearLanding() {
    if (landing) {
      landing.mark.removeAttribute("data-drop");
    }
    landing = null;
  }

  function landingAt(e, target) {
    var node = target.closest("[data-ui-events~='drop']");
    if (!node || node.id === source) {
      return null;
    }
    var child = null;
    for (var el = nodeOf(target); el && el !== node; el = nodeOf(el.parentElement)) {
      child = el;
    }
    var position = "on";
    if (child) {
      var r = child.getBoundingClientRect();
      var style = getComputedStyle(child.parentElement);
      var part = style.display === "flex" && style.flexDirection === "row"
        ? (e.clientX - r.left) / r.width : (e.clientY - r.top) / r.height;
      position = part < 0.25 ? "before" : part > 0.75 ? "after" : "on";
    }
    var mark = child || node;
    return { node: node, child: child, position: position,
             mark: mark.querySelector(":scope > [data-row]") || mark };
  }

  document.addEventListener("dragstart", function (e) {
    var target = element(e.target);
    if (target && target.matches("[draggable='true']") && target.matches(NODE) && e.dataTransfer) {
      source = target.id;
      e.dataTransfer.setData("text/plain", "");
      e.dataTransfer.effectAllowed = "move";
    }
  });

  document.addEventListener("dragover", function (e) {
    clearLanding();
    landing = source && element(e.target) ? landingAt(e, e.target) : null;
    if (landing) {
      e.preventDefault();
      landing.mark.setAttribute("data-drop", landing.position);
    }
  });

  document.addEventListener("drop", function (e) {
    var from = byId(source);
    if (from && landing) {
      e.preventDefault();
      report(landing.node, "drop", {
        value: handleOf(from),
        position: landing.position,
        child: landing.child ? handleOf(landing.child) : 0
      });
    }
    clearLanding();
  });

  document.addEventListener("dragend", function () {
    source = null;
    clearLanding();
  });

  /* ---- after a commit ---- */

  /* What the script sets on elements goes with a swap. This comes before the
     focus is put back: a control in a list that is not shown cannot have it. */
  function arrange() {
    all("[data-ui-mixed]").forEach(function (input) { input.indeterminate = true; });
    all("[data-split][data-position]").forEach(applySplit);
    arrangeShortcuts();
    arrangeBoxes();
    arrangeSpace();
    arrangeLists();
    showList();
    keepMenu();
  }

  var SCROLLED = "[data-scroll], [data-ui-rows], [data-pane], dialog, [popover]";
  var offsets = {};

  function keepOffsets() {
    offsets = {};
    all(SCROLLED).forEach(function (el) {
      if (el.id && (el.scrollTop > 0 || el.scrollLeft > 0)) {
        offsets[el.id] = { el: el, left: el.scrollLeft, top: el.scrollTop };
      }
    });
  }

  function putOffsets() {
    Object.keys(offsets).forEach(function (id) {
      var el = byId(id);
      if (el && el !== offsets[id].el) {
        el.scrollLeft = offsets[id].left;
        el.scrollTop = offsets[id].top;
      }
    });
    offsets = {};
  }

  /* Something scrolled or the window changed: what floats goes with it. */
  function moved(e) {
    var scrolled = e.type === "scroll" ? element(e.target) : null;
    if (!scrolled || !scrolled.closest("[popover]")) {
      floats.forEach(function (entry) {
        var el = byId(entry.id);
        if (el) {
          placeFloat(el);
        }
      });
      if (openCombo) {
        showList();
      }
    }
    askSoon();
  }

  document.addEventListener("scroll", moved, true);
  window.addEventListener("resize", moved);

  /* ---- the commit stream ---- */

  /* The program's request for the focus. A node behind a surface gets it when
     the surfaces over it have gone. */
  function focusNode(id) {
    var node = document.getElementById(id);
    if (!node) {
      return;
    }
    var list = node.matches(ROWS) ? node.closest("[data-ui-rows]") : null;
    if (list) {
      setCursor(list, node, true);
      node = nodeOf(list);
    }
    var place = { id: node.id, index: 0 };
    for (var i = shown.length - 1; i >= 0 && !shown[i].element.contains(node); i--) {
      if (i === 0 || shown[i - 1].element.contains(node)) {
        shown[i].back = place;
        return;
      }
    }
    focusAt(place);
  }

  var placeBefore = null;

  document.addEventListener("htmx:sseBeforeMessage", function (e) {
    var message = e.detail;
    if (message && message.type === "focus") {
      e.preventDefault();
      focusNode(message.data);
    } else if (message && message.type === "text") {
      e.preventDefault();
      onQuestion(JSON.parse(message.data), Date.now() + 2000);
    } else if (message && message.type === "layout") {
      e.preventDefault();
      onLayout(JSON.parse(message.data));
    } else {
      keepSelections();
      placeBefore = focusPlace();
      keepOffsets();
    }
  });

  document.addEventListener("htmx:sseMessage", function (e) {
    var message = e.detail;
    var root = app();
    if (root && message && message.type === "commit" && message.lastEventId) {
      root.setAttribute("data-ui-commit", message.lastEventId);
      settle(placeBefore);
    }
  });

  /* htmx gives an element of a swap the attributes of the one it replaces for a
     moment, for transitions; the page's CSP refuses a style given that way, and
     arrange() has set it anew. */
  window.htmx.config.attributesToSettle = [];

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", function () { settle(null); });
  } else {
    settle(null);
  }
})();
