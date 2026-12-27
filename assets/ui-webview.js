/* ui-webview.js -- the one static script of ui-backend-webview. MIT licence.
 *
 * Served from 'self' by the canvas asset route; evaluates nothing and writes no
 * markup: htmx does every swap. It does four things.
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
 */
(function () {
  "use strict";

  /* Event kind -> the fields sent besides handle, event and commit.
     One line, JSON: the system checks it against (webview-event-payloads). */
  const UI_EVENT_PAYLOADS = {"click":[],"change":["value"],"submit":["value"],"toggle":["value"],"select":["index"],"sort":["value"],"page":["value"],"activate":["index"],"choose":["value"],"cancel":[],"close":[],"button":["index"],"resize":["width","height"],"focus":["value"],"app-appearance":["value"],"app-scale":["value"],"shortcut":["value"]};

  var NODE = "[id^='ui-']";
  var queue = Promise.resolve();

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
    var url = root.getAttribute("data-ui-event");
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
    }).catch(function () {});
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
    if (target.type === "checkbox" && target.getAttribute("aria-readonly") === "true") {
      /* HTML has no readonly for a checkbox */
      e.preventDefault();
      return;
    }
    var sender = target.closest("[data-ui-send]");
    if (sender) {
      sendFrom(sender);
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

  var IGNORED = {
    "Shift": true, "Control": true, "Alt": true, "Meta": true, "AltGraph": true,
    "CapsLock": true, "Dead": true, "Unidentified": true, "Process": true
  };

  /* The chord of canvas-keys.js: [Ctrl+][Alt+][Shift+][Meta+]KEY. */
  function chord(e) {
    var k = e.key;
    if (typeof k !== "string" || k.length === 0 || IGNORED[k] === true) {
      return null;
    }
    var letter = k.length === 1 && k.toLowerCase() !== k.toUpperCase();
    var shiftImplied = k.length === 1 && !letter && k !== " ";
    if (k === " ") {
      k = "Space";
    } else if (k === "+") {
      k = "Plus";
    } else if (letter) {
      k = k.toLowerCase();
    }
    return (e.ctrlKey ? "Ctrl+" : "") +
      (e.altKey ? "Alt+" : "") +
      (e.shiftKey && !shiftImplied ? "Shift+" : "") +
      (e.metaKey ? "Meta+" : "") + k;
  }

  function bound(c) {
    var items = document.querySelectorAll("[data-ui-shortcut]");
    for (var i = 0; i < items.length; i++) {
      if (items[i].getAttribute("data-ui-shortcut") === c && !items[i].disabled) {
        return items[i];
      }
    }
    return null;
  }

  document.addEventListener("keydown", function (e) {
    if (e.defaultPrevented || e.isComposing) {
      return;
    }
    var target = element(e.target);
    var plain = !e.ctrlKey && !e.altKey && !e.metaKey;
    if (plain && target && (e.key === "Enter" || e.key === " ")) {
      if (e.key === "Enter" && target.tagName === "INPUT" && target.type !== "checkbox" &&
          !target.hasAttribute("data-ui-paths")) {
        if (report(nodeOf(target), "submit", { value: target.value })) {
          e.preventDefault();
        }
        return;
      }
      if (target.hasAttribute("data-ui-send") && target.tagName !== "BUTTON") {
        if (sendFrom(target)) {
          e.preventDefault();
        }
        return;
      }
    }
    var c = chord(e);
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

  /* ---- the commit stream ---- */

  function focusNode(id) {
    var node = document.getElementById(id);
    if (!node) {
      return;
    }
    var selector = "input, select, textarea, button";
    var control = node.matches(selector) ? node : node.querySelector(selector);
    (control || node).focus();
  }

  document.addEventListener("htmx:sseBeforeMessage", function (e) {
    var message = e.detail;
    if (message && message.type === "focus") {
      e.preventDefault();
      focusNode(message.data);
    }
  });

  document.addEventListener("htmx:sseMessage", function (e) {
    var message = e.detail;
    var root = app();
    if (root && message && message.type === "commit" && message.lastEventId) {
      root.setAttribute("data-ui-commit", message.lastEventId);
    }
  });
})();
