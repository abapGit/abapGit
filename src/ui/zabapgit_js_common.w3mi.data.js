/**********************************************************
 * abapGit JavaScript Function Library
 **********************************************************/

/**********************************************************
 * Where used in ABAP / ESLint hints
 **********************************************************
 *
 *  "--" is the ABAP caller
 *
 **********************************************************/

/* exported confirmInitialized
   -- zcl_abapgit_gui_page->zif_abapgit_gui_renderable~render,
      which also renders the js-error-banner it hides */

/* exported setEnvironment
   -- zcl_abapgit_gui_page->render_environment */

/* exported toggleBrowserControlWarning, displayBrowserControlFooter,
            redirectBrowserBackToSapEvent, addHotkey
   -- zcl_abapgit_gui_page->scripts */

/* exported activateLinkHints, setInitialFocusWithQuerySelector,
            enableArrowListNavigation
   -- zcl_abapgit_gui_page->render_link_hints */

/* exported enumerateUiActions
   -- zcl_abapgit_gui_page->render_command_palettes,
      as new CommandPalette( enumerateUiActions ) */

/* exported createRepoCatalogEnumerator
   -- zcl_abapgit_gui_chunk_lib->render_repo_palette,
      as new CommandPalette( createRepoCatalogEnumerator ) */

/* exported submitFormById
   -- zcl_abapgit_gui_page_db_entry->build_toolbar
   -- zcl_abapgit_gui_page_merge_res (three call sites) */

/* exported restoreScrollPosition, addMarginBottom, enumerateJumpAllFiles
   -- zcl_abapgit_gui_page_diff_base->render_scripts,
      which also does new CommandPalette( enumerateJumpAllFiles ) */

/* exported rememberScrollPosition
   -- zcl_abapgit_gui_page_repo_over, zcl_abapgit_gui_page_repo_view,
      zcl_abapgit_gui_page_db */

/* exported onDiffCollapse
   -- zcl_abapgit_gui_page_diff_base->render_diff_head */

/* exported preparePatch, registerStagePatch
   -- zcl_abapgit_gui_page_patch->render_scripts */

/* exported setKeyBindings
   -- zcl_abapgit_gui_hotkey_ctl->render_scripts */

/* exported debugOutput, describeBrowserStorage
   -- zcl_abapgit_gui_page_debuginfo->render_scripts */

/* exported perfOut, perfLog, perfClear
    -- not called from ABAP, for frontend debugging */

/* Constructors instantiated from ABAP. These need no "exported"
   directive - the XxxHelper.prototype assignments further down already
   count as a use - but they belong in the where-used list:

     new RepoOverViewHelper   zcl_abapgit_gui_page_repo_over->render_scripts
     new StageHelper          zcl_abapgit_gui_page_stage->render_scripts
     new DiffHelper           zcl_abapgit_gui_page_diff_base->render_scripts
     new DiffColumnSelection  zcl_abapgit_gui_page_diff_base->render_scripts
     new CommandPalette       see enumerateUiActions / createRepoCatalogEnumerator /
                              enumerateJumpAllFiles above                            */

/**********************************************************
 * Polyfills
 **********************************************************/

// Bind polyfill (for IE7), taken from https://developer.mozilla.org/
if (!Function.prototype.bind) {
  Function.prototype.bind = function(oThis) {
    if (typeof this !== "function") {
      throw new TypeError("Function.prototype.bind - subject is not callable");
    }

    var aArgs   = Array.prototype.slice.call(arguments, 1);
    var fToBind = this;
    var fNOP    = function() { };
    var fBound  = function() {
      return fToBind.apply(
        this instanceof fNOP ? this : oThis,
        aArgs.concat(Array.prototype.slice.call(arguments))
      );
    };

    if (this.prototype) {
      fNOP.prototype = this.prototype;
    }
    fBound.prototype = new fNOP();

    return fBound;
  };
}

// String includes polyfill, taken from https://developer.mozilla.org
if (!String.prototype.includes) {
  String.prototype.includes = function(search, start) {
    "use strict";
    if (typeof start !== "number") {
      start = 0;
    }

    if (start + search.length > this.length) {
      return false;
    } else {
      return this.indexOf(search, start) !== -1;
    }
  };
}

// String startsWith polyfill, taken from https://developer.mozilla.org
if (!String.prototype.startsWith) {
  Object.defineProperty(String.prototype, "startsWith", {
    value: function(search, pos) {
      pos = !pos || pos < 0 ? 0 : +pos;

      return this.substring(pos, pos + search.length) === search;
    }
  });
}

// forEach polyfill, taken from https://developer.mozilla.org
// used for querySelectorAll results
if (window.NodeList && !NodeList.prototype.forEach) {
  NodeList.prototype.forEach = Array.prototype.forEach;
}

/**********************************************************
 * Environment
 **********************************************************/

// What kind of GUI is abapGit displayed in? None of this changes while a page
// is up, so every fact is established once and read from here afterwards.
//
// The backend seeds what it knows from SAP's own APIs: render_environment is
// the first thing zcl_abapgit_gui_page->scripts writes, so these values are in
// place before any other script on the page runs. Everything a browser can
// establish for itself is probed here instead of being asked for.
var gEnv = {
  // Seeded by the backend (setEnvironment)
  isWebGui          : false, // SAP GUI for HTML
  isSapGuiForWindows: false, // neither of the two: SAP GUI for Java

  // Derived from the facts above in setEnvironment: the browser control SAP GUI
  // for Windows embeds, "Edge" (Chromium) or "IE". Empty on the other GUIs,
  // which embed none: the HTML GUI runs in the browser of the user, whose user
  // agent describes no browser control at all.
  browserControl: "",

  // Probed: the page runs on the IE engine, as the IE control does, whatever
  // the GUI. document.documentMode exists in no other browser.
  isInternetExplorer: !!document.documentMode,

  // Probed on first use by getSapeventPrefix, see there
  sapeventPrefix: undefined
};

// Every fact seeded here has to be declared in gEnv above. An unknown key
// would otherwise be added silently while the one it was meant to set keeps
// its default - putting back, unnoticed, the guesswork this replaces.
function setEnvironment(env) {
  for (var key in env) {
    if (Object.prototype.hasOwnProperty.call(gEnv, key)) {
      gEnv[key] = env[key];
    } else if (window.console && window.console.log) {
      window.console.log("abapGit: unknown environment key '" + key + "'");
    }
  }
  gEnv.browserControl = detectBrowserControl();
}

function detectBrowserControl() {
  if (!gEnv.isSapGuiForWindows) return "";
  return /Edg/.test(window.navigator.userAgent) ? "Edge" : "IE";
}

// The prefix a sapevent URL needs for the browser control in use. Probed from
// the links the backend rendered, because the user agent does not distinguish
// the control versions - and kept, because the control cannot change under a
// page that is already displayed. Not probed up front: common.js runs before
// the page body, and with it these links, is there.
function getSapeventPrefix() {
  if (gEnv.sapeventPrefix === undefined) {
    // Depending on the used browser control and its version, different URL schemes
    // are used which we distinguish here
    if (document.querySelector('a[href*="file:///SAPEVENT:"]')) {
      // Prefix for old (SAPGUI <= 8.00 PL3) chromium based browser control
      gEnv.sapeventPrefix = "file:///";
    } else if (document.querySelector('a[href^="sap-cust"]')) {
      // Prefix for new (SAPGUI >= 8.00 PL3 Hotfix 1) chromium based browser control
      gEnv.sapeventPrefix = "sap-cust://sap-place-holder/";
    } else {
      gEnv.sapeventPrefix = ""; // No prefix for old IE control
    }
  }
  return gEnv.sapeventPrefix;
}

/**********************************************************
 * Common functions
 **********************************************************/

// Show a filter or menu icon as on (blue) or off (grey)
function setIconActive(icon, isActive) {
  icon.classList.remove(isActive ? "grey" : "blue");
  icon.classList.add(isActive ? "blue" : "grey");
}

// Output text to the debug div
function debugOutput(text, dstID) {
  var stdout    = document.getElementById(dstID || "debug-output");
  var paragraph = document.createElement("div");

  // text is trusted, server-generated debug markup (e.g. the Debug Info table),
  // so render it as HTML rather than escaping it
  paragraph.innerHTML = text;
  stdout.appendChild(paragraph);
}

// Debug Info rows telling whether browser storage works in this control, followed by the
// stored entries as key, size and a value preview (values can be long, e.g. stage state).
// The write test removes its probe again, so the check leaves no data behind.
function describeBrowserStorage() {
  var probeKey   = "abapGitStorageProbe";
  var previewLen = 200;
  var rows       = [["Page URL", escapeHtmlText(String(window.location && window.location.href))]];
  var entries    = [];

  ["localStorage", "sessionStorage"].forEach(function(storageName) {
    var status;
    try {
      var storage = window[storageName];
      if (!storage) {
        status = "not available";
      } else {
        var keys = [];
        for (var i = 0; i < storage.length; i++) keys.push(storage.key(i));
        keys.sort().forEach(function(key) {
          var value   = String(storage.getItem(key));
          var preview = value.length > previewLen ? value.substr(0, previewLen) + "\u2026" : value;
          entries.push([storageName, escapeHtmlText(String(key)), value.length, escapeHtmlText(preview)]);
        });

        storage.setItem(probeKey, "1");
        status = storage.getItem(probeKey) === "1" ? "read/write OK" : "write not read back";
        storage.removeItem(probeKey);
        status += ", " + keys.length + " entries";
      }
    } catch (error) {
      status = "error: " + escapeHtmlText(String(error && (error.name || error.message) || error));
    }
    rows.push([storageName, status]);
  });

  var html = "<h2>Browser Storage</h2><table>" + rows.map(function(row) {
    return "<tr><td>" + row[0] + ":</td><td>" + row[1] + "</td></tr>";
  }).join("") + "</table>";

  if (entries.length) {
    html += "<br><table><tr><th>Storage</th><th>Key</th><th>Size</th><th>Value</th></tr>" + entries.map(function(entry) {
      return "<tr><td>" + entry[0] + "</td><td>" + entry[1] + "</td><td>" + entry[2]
        + "</td><td><code>" + entry[3] + "</code></td></tr>";
    }).join("") + "</table>";
  }
  return html;
}

// Set to true right before we navigate via a sapevent (form submit or a
// programmatic Back-element click), so the browser-back trap
// (redirectBrowserBackToSapEvent) can tell a self-initiated navigation from a
// genuine user Back press. See that function for details.
var gSapeventNavPending = false;

// Encode a sapevent action for the ITS "PARAMS=" slot. PARAMS carries the whole
// action including its own query string, so characters that would terminate the
// value inside the enclosing URL have to be escaped (ITS decodes the parameter
// again before handing it to the control). "?" and "=" are deliberately left
// alone so single-parameter actions keep producing the exact URL they did
// before.
function encodeItsParams(action) {
  return action.replace(/[%&#+]/g, function(character) {
    return "%" + character.charCodeAt(0).toString(16).toUpperCase();
  });
}

// Append params to a sapevent action as a query string, the way a GET form
// submit would have appended them to the action URL
function appendParamsToAction(action, params) {
  var pairs = [];
  for (var key in params) {
    pairs.push(encodeURIComponent(key) + "=" + encodeURIComponent(params[key]));
  }
  if (!pairs.length) return action;
  return action + (action.indexOf("?") === -1 ? "?" : "&") + pairs.join("&");
}

// Use a supplied form, a pre-created form or create a hidden form
// and submit with sapevent
function submitSapeventForm(params, action, method, form) {

  var isSuppliedForm = Boolean(form);

  // A GET submit replaces the action URL's query string with the form fields.
  // On WebGUI that would wipe the ITS routing parameters the wired-up form
  // action carries (~control / ~event / PARAMS), so the request no longer
  // routes as a sapevent. Carry the params in the action instead and post: the
  // desktop controls end up navigating to exactly the sapevent URL a GET submit
  // produced, and WebGUI keeps its routing parameters intact.
  if (method && method.toLowerCase() === "get") {
    action = appendParamsToAction(action, params);
    params = null;
    method = "post";
  }

  var isGlobalForm = false;

  if (!form) {
    // Reuse the page-global, server-rendered form. On WebGUI a sapevent only
    // routes through a form ITS wired up while rendering the page; a form
    // created here is not wired and the raw "sapevent:" scheme is rejected.
    // The global form is harmless on the desktop control, where its action is
    // overwritten below.
    form = document.getElementById("global_sapevent_form");
    isGlobalForm = Boolean(form);
  }
  if (!form) {
    // Fallback for a page not rendered through the standard scaffold
    form = document.createElement("form");
  }

  // The global form is shared across submits; drop fields a previous submit
  // appended so stale values do not accumulate (matters for actions that do
  // not navigate away, e.g. filtering or clipboard yank).
  if (isGlobalForm) {
    var priorFields = form.querySelectorAll("input[data-sapevent-field]");
    for (var p = 0; p < priorFields.length; p++) {
      priorFields[p].parentNode.removeChild(priorFields[p]);
    }
  }

  form.setAttribute("method", method || "post");
  var form_action = form.getAttribute("action");

  // SAP GUI for HTML: ITS wires the sapevent routing into the form while it
  // renders the page. Depending on the release (and on the form) it ends up
  // either in hidden fields, leaving a dummy action behind, or in the action:
  // ~control=116&~event=OnSAPEvent&ALINK=1&frameName=&PARAMS=stage_commit
  // The event to raise sits in PARAMS, the rest of the routing has to be kept
  // exactly as ITS set it up.
  //
  // Nothing wires up a form anywhere else, so outside the HTML GUI there is
  // nothing to look for.
  var itsParams = [];
  var originalItsParams = [];
  var isItsForm = false;
  var i;

  if (gEnv.isWebGui) {
    itsParams = form.querySelectorAll("input[name='PARAMS']");
    isItsForm = itsParams.length > 0 || /~control=/i.test(form_action);
  }

  if (itsParams.length > 0) {
    // A form can carry several of them, one per element ITS wired up (e.g. the
    // form itself plus its hidden submit button), so set all of them - a
    // request with conflicting PARAMS would raise whichever event ITS picks.
    // No escaping here, unlike the action below: the browser encodes the value
    for (i = 0; i < itsParams.length; i++) {
      originalItsParams.push(itsParams[i].value);
      itsParams[i].value = action;
    }
  } else if (isItsForm) {
    // The other ITS variant: no PARAMS fields, the routing sits in the action
    form.setAttribute("action", form_action.replace(/PARAMS=.*$/, "PARAMS=" + encodeItsParams(action)));
  } else if (/sapevent/i.test(action)) {
    form.setAttribute("action", action);
  } else {
    form.setAttribute("action", getSapeventPrefix() + "SAPEVENT:" + action);
  }

  for (var key in params) {
    var hiddenField = document.createElement("input");
    hiddenField.setAttribute("type", "hidden");
    hiddenField.setAttribute("name", key);
    hiddenField.setAttribute("value", params[key]);
    if (isGlobalForm) hiddenField.setAttribute("data-sapevent-field", "");
    form.appendChild(hiddenField);
  }

  // getElementById, not a selector: a generated form id carries a timestamp
  // and its dot would have to be escaped in a selector
  var formExistsInDOM = form.id && Boolean(document.getElementById(form.id));

  if (!formExistsInDOM) {
    document.body.appendChild(form);
  }

  if (isItsForm) {
    // ITS replaces submit() and collects the fields of the form itself, reading
    // the value of every entry of form.elements. A fieldset is part of that
    // collection but has no value, so the collection dies on any dialog using
    // field groups. Hand out an empty value for those to keep it going.
    for (i = 0; i < form.elements.length; i++) {
      if (form.elements[i].value === undefined) {
        form.elements[i].value = "";
      }
    }
  }

  try {
    submitForm(form);
  } finally {
    // A cancelled Back can leave the same settings DOM on screen. The submit
    // has consumed the temporary routing; keep the supplied form's default
    // action and ITS fields ready for its next command (especially Save).
    if (isSuppliedForm) {
      if (form_action === null) form.removeAttribute("action");
      else form.setAttribute("action", form_action);
      for (i = 0; i < itsParams.length; i++) {
        itsParams[i].value = originalItsParams[i];
      }
    }
  }
}

// Trigger a server-rendered sapevent element (anchor / submit input) the way a
// user click would. Flag the navigation as self-initiated first, so the
// browser-back trap ignores any popstate the browser control emits while
// handling it (mirrors submitSapeventForm). Some callers (command palette)
// pass anchors that are not sapevents (onclick / plain links); those must not
// arm the flag - it would never be consumed and the next genuine Back press
// would be swallowed.
function clickSapEvent(element) {
  // Main submit inputs inherit the event from their form rather than carrying
  // a formaction of their own.
  var formAction = element.type === "submit" && element.form
    ? element.form.getAttribute("action") : "";
  var isSapEvent = element.getAttribute("data-sapevent")
    || /sapevent/i.test(element.hrefsav || element.href || element.getAttribute("formaction") || formAction || "");
  if (isSapEvent) gSapeventNavPending = true;
  element.click();
}

// Set focus to an element with query selector
function setInitialFocusWithQuerySelector(sSelector, bFocusParent) {
  var oSelected = document.querySelector(sSelector);

  if (oSelected) {
    if (bFocusParent) {
      oSelected.parentElement.focus();
    } else {
      oSelected.focus();
    }
  }
}

// Submit an existing, server-rendered sapevent form (its action carries the
// event, so nothing has to be rewritten here).
//
// Flag the navigation as self-initiated first, so the browser-back trap ignores
// the popstate the browser control emits while handling it (mirrors
// submitSapeventForm / clickSapEvent). Without the flag the trap reads that
// popstate as a user Back press and fires go_back, which supersedes the submit:
// the page returns without saving on the Edge control, while the IE control -
// where the trap never arms - is unaffected.
function submitForm(form) {
  gSapeventNavPending = true;
  form.submit();
}

function submitFormById(id) {
  submitForm(document.getElementById(id));
}

// The error banner only reports a page that failed to initialize: once
// confirmInitialized has hidden it, an error in an event handler would go
// unnoticed. Show it again with the error, so a user on a browser control we
// cannot test ourselves can tell us what broke.
//
// Only errors of this script and of the inline page scripts count. Others are
// not ours to report - on WebGUI, ITS runs scripts of its own - and a script
// of another origin reports nothing but "Script error." anyway. The first
// error is the one worth reporting, later ones are mostly its consequences.
var gScriptErrorReported = false;
var gCommonJsUrlPattern  = /(^|\/)js\/common\.js(\?|$)/;

function isOwnScript(url) {
  var page = String(window.location && window.location.href).replace(/#.*$/, "");
  return gCommonJsUrlPattern.test(url) || url.replace(/#.*$/, "") === page;
}

function reportScriptError(message, url, line) {
  var errorBanner = document.getElementById("js-error-banner");
  if (gScriptErrorReported || !errorBanner || !url || !isOwnScript(url)) return;
  gScriptErrorReported = true;

  var icon = errorBanner.querySelector("i");
  var file = gCommonJsUrlPattern.test(url) ? "common.js" : "page script";
  while (errorBanner.firstChild) errorBanner.removeChild(errorBanner.firstChild);
  if (icon) errorBanner.appendChild(icon);
  errorBanner.appendChild(document.createTextNode(" JavaScript error: " + message
    + " (" + file + (line ? ":" + line : "") + "), please log an issue"));
  errorBanner.style.animationName = "none"; // skip the delay in the css, the error is known now
  errorBanner.style.display = "";
}

window.addEventListener("error", function(event) {
  reportScriptError(event.message, event.filename, event.lineno);
});

// Confirm JS initialization
function confirmInitialized() {
  var errorBanner = document.getElementById("js-error-banner");
  if (errorBanner) {
    errorBanner.style.display = "none";
  }
  // No "js: OK" note on success: the js-error-banner already speaks up if setup fails
  // Last: an optional feature must not keep the page from confirming its setup
  initializeWebGuiBusyLock();
}

var gWebGuiBusyLock;

// WebGUI's Lightspeed shell locks during a round trip, but its event handling
// does not cover this HTML-viewer iframe. Follow its lifecycle rather than
// guessing completion from page loads: some SAP events leave this page intact.
function initializeWebGuiBusyLock() {
  if (!gEnv.isWebGui || gWebGuiBusyLock) return;
  var shell;
  try {
    var sap = window.parent.sap;
    // WebGUI deletes sap.g4h.$ after bootstrapping. These aliases survive.
    shell = sap && sap.its && sap.its.LS;
    if (!shell) shell = window.parent.mysap && window.parent.mysap.LS;
    // LS exposes a facade; event subscriptions belong to its internal provider.
    if (shell && typeof shell.oGetInternal === "function") shell = shell.oGetInternal(window.parent.UCF_System);
  } catch (error) { // eslint-disable-line no-unused-vars
    return; // Cross-origin embedding, or a WebGUI release without these hooks
  }
  if (!shell || !shell.E_EVENTS || !shell.E_EVENTS.Lock || !shell.E_EVENTS.Unlock
      || typeof shell.attachEvent !== "function" || typeof shell.detachEvent !== "function"
      || typeof shell.bLocked !== "function") return;

  var overlay = document.createElement("div");
  overlay.className = "webgui-busy-lock";
  overlay.tabIndex = -1;
  overlay.hidden = true;
  overlay.setAttribute("role", "status");
  overlay.setAttribute("aria-label", "Working...");
  var message = document.createElement("span");
  message.textContent = "Working...";
  overlay.appendChild(message);
  document.body.appendChild(overlay);
  var previousFocus;
  var previousBusy;
  var locked = false;
  var inputEvents = ["click", "dblclick", "mousedown", "mouseup", "pointerdown", "pointerup",
    "touchstart", "touchmove", "touchend", "wheel", "keydown", "keypress", "keyup", "submit", "contextmenu"];

  function isShellLocked() {
    try {
      return shell.bLocked();
    } catch (error) { // eslint-disable-line no-unused-vars
      return false;
    }
  }

  function blockInput(event) {
    if (!locked) return;
    // Self-healing: an Unlock notification that never arrived must not leave
    // the page blocked for good. The first input after it frees the page.
    if (!isShellLocked()) {
      listener.unlock();
      return;
    }
    event.preventDefault();
    event.stopImmediatePropagation();
  }

  var listener = {
    lock: function() {
      if (locked) return;
      locked = true;
      previousFocus = document.activeElement;
      previousBusy = document.body.getAttribute("aria-busy");
      document.body.setAttribute("aria-busy", "true");
      overlay.hidden = false;
      overlay.focus({ preventScroll: true });
    },
    unlock: function() {
      if (!locked) return;
      locked = false;
      var restoreFocus = document.activeElement === overlay;
      overlay.hidden = true;
      if (previousBusy === null) document.body.removeAttribute("aria-busy");
      else document.body.setAttribute("aria-busy", previousBusy);
      if (restoreFocus && previousFocus && document.body.contains(previousFocus)) {
        previousFocus.focus({ preventScroll: true });
      }
    }
  };
  function destroy() {
    try {
      shell.detachEvent(shell.E_EVENTS.Lock, listener, "lock");
      shell.detachEvent(shell.E_EVENTS.Unlock, listener, "unlock");
    } catch (error) { // eslint-disable-line no-unused-vars
      // Nothing left to undo for a subscription the shell never took
    }
    inputEvents.forEach(function(name) { window.removeEventListener(name, blockInput, true) });
    window.removeEventListener("pagehide", destroy);
    listener.unlock();
    if (overlay.parentNode) overlay.parentNode.removeChild(overlay);
    gWebGuiBusyLock = null;
  }

  // The shell hooks are internals of Lightspeed, not an API. A release that
  // rejects the subscription gets no busy lock - never a half-attached one
  // that locks on Lock and misses the Unlock.
  try {
    shell.attachEvent(shell.E_EVENTS.Lock, listener, "lock");
    shell.attachEvent(shell.E_EVENTS.Unlock, listener, "unlock");
  } catch (error) { // eslint-disable-line no-unused-vars
    destroy();
    return;
  }
  inputEvents.forEach(function(name) {
    window.addEventListener(name, blockInput, { capture: true, passive: false });
  });
  window.addEventListener("pagehide", destroy);
  gWebGuiBusyLock = listener;
  if (isShellLocked()) listener.lock();
}

window.addEventListener("pageshow", function() { initializeWebGuiBusyLock() });

/**********************************************************
 * Performance utils (for debugging)
 **********************************************************/

var gPerf = [];

function perfOut(prefix) {
  var totals = {};
  for (var i = gPerf.length - 1; i >= 0; i--) {
    if (!totals[gPerf[i].name]) totals[gPerf[i].name] = { count: 0, time: 0 };

    totals[gPerf[i].name].time  += gPerf[i].time;
    totals[gPerf[i].name].count += 1;
  }

  var keys = Object.keys(totals);
  for (var j = keys.length - 1; j >= 0; j--) {
    console.log(prefix
      + " " + keys[j] + ": "
      + totals[keys[j]].time.toFixed(3) + "ms"
      + " (" + totals[keys[j]].count.toFixed() + ")");
  }
}

function perfLog(name, startTime) {
  gPerf.push({ name: name, time: window.performance.now() - startTime });
}

function perfClear() {
  gPerf = [];
}

/**********************************************************
 * Keyboard
 **********************************************************/

// The page-wide key handlers all register here, and one document listener per
// event type calls them in a fixed order. Who sees a key first matters: link
// hints must consume a hint code before the repository overview reads its digits
// as row moves, and later handlers skip a key an earlier one consumed
// (event.defaultPrevented). Registering them directly left that order to the
// order in which the ABAP pages happen to render their scripts.
//
// keypress and keydown stay separate events: keypress carries the typed
// character (the one reliable source of it on the IE control), keydown the keys
// that type none, like the arrows and F1.
// Not in here, on purpose: listeners of single elements (inputs, popups) and
// the source viewer's capturing listeners while it is open.
var gKeyboard = {
  order: {
    sourceViewer: 10, // Ctrl+Shift+?, a troubleshooting key that no page shortcut may take
    browserBack : 15, // Alt+Left in SAP GUI for Java; Escape on the Edge control and WebGUI
    linkHints   : 20,
    menus       : 30, // arrow keys through dropdown menus (KeyNavigation)
    palette     : 40, // the toggle keys of the command palettes
    page        : 50, // shortcuts of the page helpers (repository overview, stage)
    hotkeys     : 60
  },
  handlers: {}
};

gKeyboard.on = function(type, order, handler) {
  var handlers = gKeyboard.handlers[type];
  if (!handlers) {
    handlers = gKeyboard.handlers[type] = [];
    document.addEventListener(type, function(event) { gKeyboard.dispatch(type, event) });
  }
  // after all handlers of the same order, so these keep their registration order
  // (Array.prototype.sort is not stable on the IE control)
  var i = handlers.length;
  while (i > 0 && handlers[i - 1].order > order) i--;
  handlers.splice(i, 0, { order: order, handler: handler });
};

// A failing handler must not take the later ones down with it, as it did not
// while each had a listener of its own. Its error is rethrown afterwards, for
// the error banner (see confirmInitialized).
gKeyboard.dispatch = function(type, event) {
  var handlers = gKeyboard.handlers[type].slice(); // a handler may register another one
  var firstError;
  for (var i = 0; i < handlers.length; i++) {
    try {
      handlers[i].handler(event);
    } catch (error) {
      if (firstError === undefined) firstError = error;
    }
  }
  if (firstError !== undefined) throw firstError;
};

// Does the element take this key itself, as text or to move its caret? Then
// it is no shortcut. A read-only field takes no text, so letter and digit
// shortcuts stay on there, but it still moves its caret with the arrow keys.
gKeyboard.isTakenByField = function(element, isArrowKey) {
  if (!element) return false;
  if (element.isContentEditable) return true;
  if (!/^(INPUT|TEXTAREA|SELECT)$/.test(element.nodeName || "")) return false;
  return isArrowKey || !element.readOnly;
};

// Is the user typing? Then letter and digit shortcuts must leave the key alone
gKeyboard.isTyping = function() {
  return gKeyboard.isTakenByField(document.activeElement, false);
};

// For keydown: -1 for arrow up, 1 for arrow down, 0 for any other key.
// IE and old Edge name them "Up" and "Down", older controls only give the key code.
gKeyboard.getVerticalArrow = function(event) {
  if (event.key === "ArrowUp" || event.key === "Up" || event.keyCode === 38) return -1;
  if (event.key === "ArrowDown" || event.key === "Down" || event.keyCode === 40) return 1;
  return 0;
};

/**********************************************************
 * Repo Overview Logic
 **********************************************************/

function findStyleSheetByName(name) {
  for (var s = 0; s < document.styleSheets.length; s++) {
    var styleSheet = document.styleSheets[s];
    var classes    = styleSheet.cssRules || styleSheet.rules;
    for (var i = 0; i < classes.length; i++) {
      if (classes[i].selectorText === name) return classes[i];
    }
  }
}

// Browser storage is optional in embedded controls and can contain stale data.
function readStoredState(storageName, key) {
  try {
    var storage = window[storageName];
    var data = storage && JSON.parse(storage.getItem(key));
    return data && typeof data === "object" && !Array.isArray(data) ? data : null;
  } catch (error) { // eslint-disable-line no-unused-vars
    return null;
  }
}

function readStoredValue(storageName, key) {
  try {
    var storage = window[storageName];
    return storage ? storage.getItem(key) : null;
  } catch (error) { // eslint-disable-line no-unused-vars
    return null;
  }
}

function writeStoredState(storageName, key, data) {
  try {
    var storage = window[storageName];
    if (storage) storage.setItem(key, JSON.stringify(data));
  } catch (error) { // eslint-disable-line no-unused-vars
    // Navigation and selection must still work when persistence is unavailable.
  }
}

function escapeHtmlText(text) {
  return text.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
}

// Scroll only when needed, aligning to the nearest edge (IE lacks scrollIntoView options).
// At the top, align below the header: once sticky, it covers the top of the viewport.
function scrollRowIntoView(row) {
  if (!row.getBoundingClientRect) return;
  var rect   = row.getBoundingClientRect();
  var header = document.getElementById("header");
  var top    = header && header.getBoundingClientRect ? Math.max(0, header.getBoundingClientRect().bottom) : 0;
  if (rect.top < top) {
    window.scrollBy(0, rect.top - top);
  } else if (rect.bottom > (window.innerHeight || document.documentElement.clientHeight)) {
    row.scrollIntoView(false);
  }
}

function RepoOverViewHelper(opts) {
  if (opts && opts.focusFilterKey) {
    this.focusFilterKey = opts.focusFilterKey;
  }
  this.setHooks();
  this.pageId                   = (opts && opts.pageId) ? opts.pageId : "RepoOverViewHelperState";
  this.isDetailsDisplayed       = false;
  this.isOnlyFavoritesDisplayed = false;
  this.detailCssClass           = findStyleSheetByName(".repo-overview .ro-detail");

  setIconActive(document.getElementById("icon-filter-detail"), this.isDetailsDisplayed);
  this.registerRowSelection();
  this.registerKeyboardShortcuts();
}

RepoOverViewHelper.prototype.setHooks = function() {
  window.onload = this.onPageLoad.bind(this);
};

RepoOverViewHelper.prototype.onPageLoad = function() {
  var data = readStoredState("localStorage", this.pageId);
  if (data && data.isDetailsDisplayed === true) this.toggleItemsDetail(true);
  this.selectRowByIndex(0);
  if (data && typeof data.selectedRepoKey === "string") {
    this.selectRowByRepoKey(data.selectedRepoKey);
  }
};

RepoOverViewHelper.prototype.registerKeyboardShortcuts = function() {
  var self = this;
  gKeyboard.on("keypress", gKeyboard.order.page, function(event) {
    // Leave keys typed elsewhere alone: in the filter or the command palette,
    // or as a link hint code - its digits would otherwise move the selection,
    // and the action links with it, before the hint activates one of them
    if (event.defaultPrevented || LinkHints.areHintsDisplayed || gKeyboard.isTyping()) {
      return;
    }
    if (self.focusFilterKey && event.key === self.focusFilterKey && !CommandPalette.isVisible()) {
      var filterInput = document.getElementById("filter");
      if (filterInput) filterInput.focus();
      event.preventDefault();
      return;
    }

    var keycode = event.keyCode;

    if (keycode === 13 && document.activeElement.tagName.toLowerCase() !== "input") {
      // "enter" to open, unless command field has focus
      self.openSelectedRepo();
    } else if (keycode === 52 || keycode === 56) {
      // "4,8" for previous, digits are the numlock keys
      // NB: keypress does not detect arrows, they are handled on keydown below
      self.selectAdjacentRow(-1);
    } else if (keycode === 54 || keycode === 50) {
      // "6,2" for next
      self.selectAdjacentRow(1);
    }
  });

  // Arrows only fire keydown. Only the arrow keys are handled here: keydown keycodes
  // differ from keypress ones (e.g. 100 is "d" on keypress but numpad-4 on keydown).
  gKeyboard.on("keydown", gKeyboard.order.page, function(event) {
    if (event.defaultPrevented || event.ctrlKey || event.altKey || event.metaKey || event.shiftKey) return;
    if (CommandPalette.isVisible() || !self.isArrowNavigationTarget(document.activeElement)) return;

    var offset = gKeyboard.getVerticalArrow(event);
    if (!offset) return;
    self.selectAdjacentRow(offset);
    event.preventDefault(); // the selected row is scrolled into view instead
  });
};

// Leave arrows to form fields and to menus (KeyNavigation moves through dropdown items)
RepoOverViewHelper.prototype.isArrowNavigationTarget = function(element) {
  if (gKeyboard.isTakenByField(element, true)) return false;
  for (var el = element; el && el.nodeName; el = el.parentElement) {
    if (el.nodeName === "LI") return false;
  }
  return true;
};

RepoOverViewHelper.prototype.selectAdjacentRow = function(offset) {
  var rows     = Array.prototype.slice.call(this.getVisibleRows());
  var selected = document.querySelector(".repo-overview tr.selected");
  var index    = rows.indexOf(selected);
  if (index < 0 || index + offset < 0 || index + offset >= rows.length) return;

  this.selectRowByIndex(index + offset);
  scrollRowIntoView(rows[index + offset]);
};

RepoOverViewHelper.prototype.openSelectedRepo = function() {
  var selectedRow = document.querySelector(".repo-overview tr.selected");
  if (!selectedRow) return;
  this.selectedRepoKey = selectedRow.dataset.key;
  this.saveLocalStorage();
  document.querySelector(".repo-overview tr.selected td.ro-go a").click();
};

RepoOverViewHelper.prototype.selectRowByIndex = function(index) {
  var rows = this.getVisibleRows();
  if (index >= 0 && index < rows.length) {
    var selectedRow = rows[index];
    if (selectedRow.classList.contains("selected")) {
      return;
    }

    this.deselectAllRows();
    rows[index].classList.add("selected");
    this.selectedRepoKey = selectedRow.dataset.key;
    this.updateActionLinks(selectedRow);
    this.saveLocalStorage();
  }
};

RepoOverViewHelper.prototype.selectRowByRepoKey = function(key) {
  var rows = document.querySelectorAll(".repo-overview tbody tr");
  var row;
  for (var i = 0; i < rows.length; i++) {
    if (rows[i].dataset.key === key) { row = rows[i]; break }
  }
  if (!row) return;
  // navigation to already selected repo
  if (row.dataset.key === key && row.classList.contains("selected")) {
    return;
  }

  this.deselectAllRows();
  row.classList.add("selected");
  this.selectedRepoKey = key;
  this.updateActionLinks(row);
  this.saveLocalStorage();
};

RepoOverViewHelper.prototype.updateActionLinks = function(selectedRow) {
  // now we have a repo selected, determine which action buttons are relevant
  var selectedRepoKey       = selectedRow.dataset.key;
  var selectedRepoIsOffline = selectedRow.dataset.offline === "X";
  var reKey                 = /key=(#|\d+)$/;
  var newKey                = "key=" + selectedRepoKey;

  var actionLinks = document.querySelectorAll("a.action_link");
  actionLinks.forEach(function(link) {
    // adjust repo key in urls
    // Use the raw attribute: the href property is the browser's normalized URL, which the
    // SAP GUI for Java control turns into "sapevent://go_stage/?key=..." (action "//go_stage/")
    var href = link.getAttribute("href");
    if (href) link.setAttribute("href", href.replace(reKey, newKey));

    // SAP GUI for HTML rewrites links and saves the original in hrefsav
    // see /sap/public/icmandir/its/lsgui/js/htmlviewer.js
    if (link.hrefsav) {
      link.hrefsav = link.hrefsav.replace(reKey, newKey);
    }

    // keep the backend's action marker in sync with the rewritten href, so it
    // stays a faithful description of what clicking the link will do
    var sapevent = link.getAttribute("data-sapevent");
    if (sapevent) {
      link.setAttribute("data-sapevent", sapevent.replace(reKey, newKey));
    }

    // toggle button visibility
    if (link.classList.contains("action_offline_repo")) {
      if (selectedRepoIsOffline) {
        link.parentElement.classList.add("enabled");
      } else {
        link.parentElement.classList.remove("enabled");
      }
    }
    else if (link.classList.contains("action_online_repo")) {
      if (!selectedRepoIsOffline) {
        link.parentElement.classList.add("enabled");
      } else {
        link.parentElement.classList.remove("enabled");
      }
    }
    else {
      // if the action is for both repository types, it will only have the .action_link class
      // it still needs to be toggled as we want to hide everything if no repo is selected
      link.parentElement.classList.add("enabled");
    }
  });
};

RepoOverViewHelper.prototype.deselectAllRows = function() {
  document.querySelectorAll(".repo-overview tbody tr").forEach(function(x) {
    x.classList.remove("selected");
  });
};

RepoOverViewHelper.prototype.getVisibleRows = function() {
  return document.querySelectorAll(".repo-overview tbody tr:not(.nodisplay)");
};

RepoOverViewHelper.prototype.registerRowSelection = function() {
  var self = this;
  document.querySelectorAll(".repo-overview tr td:not(.ro-go)").forEach(function(repoListRowCell) {
    repoListRowCell.addEventListener("click", function() {
      self.selectRowByRepoKey(this.parentElement.dataset.key);
    });
  });

  document.querySelectorAll(".repo-overview tr td.ro-go").forEach(function(openRepoIcon) {
    openRepoIcon.addEventListener("click", function() {
      var selectedRow = this.parentElement;
      self.selectRowByRepoKey(selectedRow.dataset.key);
      self.openSelectedRepo();
    });
  });
};

RepoOverViewHelper.prototype.toggleRepoListDetail = function(forceDisplay) {
  if (this.detailCssClass) {
    this.toggleItemsDetail(forceDisplay);
    this.saveLocalStorage();
  }
};

RepoOverViewHelper.prototype.toggleItemsDetail = function(forceDisplay) {
  if (this.detailCssClass) {
    this.isDetailsDisplayed = forceDisplay || !this.isDetailsDisplayed;

    // change layout to wide if details are displayed
    if (this.isDetailsDisplayed) {
      document.body.classList.remove("centered");
      document.body.classList.add("full_width");
    } else {
      document.body.classList.add("centered");
      document.body.classList.remove("full_width");
    }

    this.detailCssClass.style.display = this.isDetailsDisplayed ? "" : "none";

    setIconActive(document.getElementById("icon-filter-detail"), this.isDetailsDisplayed);
  }
};

RepoOverViewHelper.prototype.saveLocalStorage = function() {
  var data = {
    isDetailsDisplayed      : this.isDetailsDisplayed,
    isOnlyFavoritesDisplayed: this.isOnlyFavoritesDisplayed,
    selectedRepoKey         : this.selectedRepoKey,
  };
  writeStoredState("localStorage", this.pageId, data);
};

/**********************************************************
 * Staging Logic
 **********************************************************/

// Stage helper constructor
function StageHelper(params) {
  this.pageSeed        = params.seed;
  this.formAction      = params.formAction;
  this.patchAction     = params.patchAction;
  this.stageAllAction  = params.stageAllAction;
  this.user            = params.user;
  this.ids             = params.ids;
  this.selectedCount   = 0;
  this.filteredCount   = 0;
  this.lastFilterValue = "";
  this.focusFilterKey  = params.focusFilterKey;

  // DOM nodes
  this.dom = {
    stageTab    : document.getElementById(params.ids.stageTab),
    commitBtn   : document.getElementById(params.ids.commitBtn),
    patchBtn    : document.getElementById(params.ids.patchBtn),
    objectSearch: document.getElementById(params.ids.objectSearch),
  };

  // Server-rendered "Add All and Commit (n)" / "Patch All (n)" labels
  // (commit label is empty if nothing to commit by default)
  this.commitAllLabel = this.dom.commitBtn.innerHTML;
  this.patchAllLabel  = this.dom.patchBtn.innerHTML;

  // Table columns (autodetection)
  this.colIndex      = this.detectColumns();
  this.filterTargets = ["name", "user", "transport"];

  // Constants
  this.HIGHLIGHT_STYLE = "highlight";
  this.STATUS          = {
    add    : "A",
    remove : "R",
    ignore : "I",
    reset  : "?",
    isInvalid: function(status) { return "ARI?".indexOf(status) === -1 }
  };

  this.TEMPLATES = {
    cmdReset : "<a>reset</a>",
    cmdLocal : "<a>add</a>",
    cmdRemote: "<a>ignore</a><a>remove</a>"
  };

  this.setHooks();
  if (this.user) this.injectFilterMe();
  Hotkeys.addHotkeyToHelpSheet("^Enter", "Commit");
}

StageHelper.prototype.injectFilterMe = function() {
  var tabFirstHead = this.dom.stageTab.tHead.rows[0];
  if (!tabFirstHead || tabFirstHead.className !== "local") {
    return; // for the case only "remove part" is displayed
  }
  var changedByHead = tabFirstHead.cells[this.colIndex.user];

  changedByHead.innerText = changedByHead.innerText + " (";

  var a = document.createElement("A");
  a.appendChild(document.createTextNode("me"));
  a.onclick   = this.onFilterMe.bind(this);
  a.href      = "#";
  a.title     = "Filter changed by ";
  a.className = "command"; // expose to command palette (enumerateUiActions)
  changedByHead.appendChild(a);
  changedByHead.appendChild(document.createTextNode(")"));
};

StageHelper.prototype.onFilterMe = function() {
  this.dom.objectSearch.value = this.dom.objectSearch.value === this.user ? "" : this.user;
  this.onFilter({ type: "keypress", which: 13, target: this.dom.objectSearch });
};

// Hook global click listener on table, load/unload actions
StageHelper.prototype.setHooks = function() {
  gKeyboard.on("keypress", gKeyboard.order.page, this.onCtrlEnter.bind(this));
  this.dom.stageTab.onclick        = this.onTableClick.bind(this);
  this.dom.commitBtn.onclick       = this.submitCommit.bind(this);
  this.dom.patchBtn.onclick        = this.submitPatch.bind(this);
  this.dom.objectSearch.oninput    = this.onFilter.bind(this);
  this.dom.objectSearch.onkeypress = this.onFilter.bind(this);
  // SAP GUI for HTML renders the page in an ITS-managed iframe and replaces
  // that iframe on every navigation instead of navigating it. A frame torn
  // down that way gets pagehide, never beforeunload, so listening only for
  // beforeunload loses the table state there. The embedded controls of the
  // desktop GUIs predate pagehide, so keep both - storing twice is harmless,
  // it writes the same state under the same key.
  window.addEventListener("beforeunload", this.onPageUnload.bind(this));
  window.addEventListener("pagehide", this.onPageUnload.bind(this));
  window.addEventListener("load", this.onPageLoad.bind(this));

  var self = this;
  gKeyboard.on("keypress", gKeyboard.order.page, function(event) {
    // the same guard as on the repository overview, where typing in the
    // filter itself is covered by gKeyboard.isTyping as well
    if (event.defaultPrevented || LinkHints.areHintsDisplayed || gKeyboard.isTyping()) return;
    if (self.focusFilterKey && event.key === self.focusFilterKey && !CommandPalette.isVisible()) {

      self.dom.objectSearch.focus();
      event.preventDefault();
    }
  });
};

// Detect column index
StageHelper.prototype.detectColumns = function() {
  var dataRow  = this.dom.stageTab.tBodies[0].rows[0];
  var colIndex = {};

  for (var i = dataRow.cells.length - 1; i >= 0; i--) {
    if (dataRow.cells[i].className) colIndex[dataRow.cells[i].className] = i;
  }

  return colIndex;
};

// Store table state on leaving the page
StageHelper.prototype.onPageUnload = function() {
  writeStoredState("sessionStorage", this.pageSeed, this.collectData());
};

// Re-store table state on entering the page
StageHelper.prototype.onPageLoad = function() {
  var data = readStoredState("sessionStorage", this.pageSeed);

  this.iterateStageTab(true, function(row) {
    var status = data && data[this.getPlainText(row.cells[this.colIndex["name"]])];
    if (typeof status !== "string" || status.length !== 1 || this.STATUS.isInvalid(status)) status = this.STATUS.reset;
    this.updateRow(row, status);
  });

  this.updateMenu();
  if (this.dom.objectSearch.value) {
    this.applyFilterValue(this.dom.objectSearch.value);
  }
};

// Table event handler, change status
StageHelper.prototype.onTableClick = function(event) {
  var target = event.target || event.srcElement;
  if (!target) return;

  var td;
  if (target.tagName === "A") {
    td = target.parentNode;
  } else if (target.tagName === "TD") {
    td = target;
    if (td.children.length === 1 && td.children[0].tagName === "A") {
      target = td.children[0];
    } else return;
  } else return;

  if (["TD", "TH"].indexOf(td.tagName) === -1 || td.className !== "cmd") return;

  var status    = this.STATUS[target.innerText]; // Convert anchor text to status
  var targetRow = td.parentNode;

  if (td.tagName === "TD") {
    this.updateRow(targetRow, status);
  } else { // TH
    this.iterateStageTab(true, function(row) {
      if (row.style.display !== "none"           // Not filtered out
        && row.className === targetRow.className // Same context as header
      ) {
        this.updateRow(row, status);
      }
    });
  }

  this.updateMenu();
};

StageHelper.prototype.onCtrlEnter = function(e) {
  if (e.ctrlKey && (e.which === 10 || e.key === "Enter")) {
    this.submitCommit();
  }
};

// Search object
StageHelper.prototype.onFilter = function(e) {
  if ( // Enter hit or clear, IE SUCKS !
    e.type === "input" && !e.target.value && this.lastFilterValue
    || e.type === "keypress" && (e.which === 13 || e.key === "Enter") && !e.ctrlKey) {

    this.applyFilterValue(e.target.value);
    submitSapeventForm({ filterValue: e.target.value }, "stage_filter", "post");
  }
};

StageHelper.prototype.applyFilterValue = function(sFilterValue) {
  var pattern;
  try {
    pattern = new RegExp(sFilterValue, "gi");
  } catch (error) { // eslint-disable-line no-unused-vars
    // Keep regex searches, but treat an incomplete expression as literal text.
    pattern = new RegExp(sFilterValue.replace(/[.*+?^${}()|[\]\\]/g, "\\$&"), "gi");
  }
  this.lastFilterValue = sFilterValue;
  this.filteredCount   = this.iterateStageTab(true, this.applyFilterToRow, sFilterValue, pattern);
  this.updateMenu();
};

// Get plain text of a cell, ignoring injected link-hint spans.
// innerText is not reliable for this: while the stage table is hidden
// (iterateStageTab change mode), it includes display:none descendants,
// so the link-hint codes would leak into the file names
StageHelper.prototype.getPlainText = function(elem) {
  return getTextWithoutLinkHints(elem);
};

// Apply filter to a single stage line - hide or show
StageHelper.prototype.applyFilterToRow = function(row, filter, pattern) {
  // Collect data cells
  var targets = this.filterTargets.map(function(attr) {
    // Get the innermost tag with the text we want to filter
    // <td>text</td>: elem = td-tag
    // <td><span><i></i><a>text</a></span></td>: elem = a-tag
    // <td><span><i></i><span>text</span></span></td>: elem = inner span-tag (no link, e.g. user "UNKNOWN")
    var elem  = row.cells[this.colIndex[attr]];
    var elemA = elem.getElementsByTagName("A")[0];
    var spans = elem.getElementsByTagName("SPAN");

    if (elemA) elem = elemA;
    else if (spans.length) elem = spans[spans.length - 1];
    return {
      elem     : elem,
      plainText: this.getPlainText(elem).replace(/ /g, "\u00a0"), // without tags, with encoded spaces
      curHtml  : elem.innerHTML
    };
  }, this);

  var isVisible = false;

  // Apply filter to cells, mark filtered text
  for (var i = targets.length - 1; i >= 0; i--) {
    var target = targets[i];
    var matched = false;
    var end = 0;
    var html = "";
    if (filter) {
      target.plainText.replace(pattern, function(match) {
        // Named capture groups add a final groups object in modern browsers.
        var offset = arguments[arguments.length - (typeof arguments[arguments.length - 1] === "object" ? 3 : 2)];
        matched = true;
        html += escapeHtmlText(target.plainText.substring(end, offset)) +
          "<mark>" + escapeHtmlText(match) + "</mark>";
        end = offset + match.length;
        return match;
      });
    }
    target.newHtml = html + escapeHtmlText(target.plainText.substring(end));
    target.isChanged = target.newHtml !== target.curHtml;
    isVisible = isVisible || !filter || matched;
  }

  // Update DOM
  row.style.display = isVisible ? "" : "none";
  for (var j = targets.length - 1; j >= 0; j--) {
    if (targets[j].isChanged) targets[j].elem.innerHTML = targets[j].newHtml;
  }
  return isVisible ? 1 : 0;
};

// Get how status should affect object counter
StageHelper.prototype.getStatusImpact = function(status) {
  if (typeof status !== "string"
    || status.length !== 1
    || this.STATUS.isInvalid(status)) {
    alert("Unknown status");
    return 0; // avoid NaN propagating into the counters
  } else {
    return (status !== this.STATUS.reset) ? 1: 0;
  }
};

// Update table line
StageHelper.prototype.updateRow = function(row, newStatus) {
  var oldStatus = row.cells[this.colIndex["status"]].innerText;

  if (oldStatus !== newStatus) {
    this.updateRowStatus(row, newStatus);
    this.updateRowCommand(row, newStatus);
  } else if (!row.cells[this.colIndex["cmd"]].children.length) {
    this.updateRowCommand(row, newStatus); // For initial run
  }

  this.selectedCount += this.getStatusImpact(newStatus) - this.getStatusImpact(oldStatus);
};

// Update Status cell (render set of commands)
StageHelper.prototype.updateRowStatus = function(row, status) {
  row.cells[this.colIndex["status"]].innerText = status;
  if (status === this.STATUS.reset) {
    row.cells[this.colIndex["status"]].classList.remove(this.HIGHLIGHT_STYLE);
  } else {
    row.cells[this.colIndex["status"]].classList.add(this.HIGHLIGHT_STYLE);
  }
};

// Update Command cell (render set of commands)
StageHelper.prototype.updateRowCommand = function(row, status) {
  var cell = row.cells[this.colIndex["cmd"]];
  if (status === this.STATUS.reset) {
    cell.innerHTML = (row.className === "local")
      ? this.TEMPLATES.cmdLocal
      :     this.TEMPLATES.cmdRemote;
  } else {
    cell.innerHTML = this.TEMPLATES.cmdReset;
  }
};

StageHelper.prototype.calculateActiveCommitCommand = function() {
  var active;
  if (this.selectedCount > 0) {
    active = "selected";
  } else if (this.lastFilterValue) {
    active = "filtered";
  } else {
    active = "default";
  }
  return active;
};

// Update commit/patch toolbar button labels according to the active command
StageHelper.prototype.updateMenu = function() {
  var display = this.calculateActiveCommitCommand();

  var commitLabels = {
    "default" : this.commitAllLabel,
    "selected": "Commit <b>Selected</b> (" + this.selectedCount + ")",
    "filtered": "Add <b>Filtered</b> and Commit (" + this.filteredCount + ")"
  };
  this.dom.commitBtn.innerHTML = commitLabels[display];

  var patchLabels = {
    "default" : this.patchAllLabel,
    "selected": "Patch <b>Selected</b> (" + this.selectedCount + ")",
    "filtered": "Patch <b>Filtered</b> (" + this.filteredCount + ")"
  };
  this.dom.patchBtn.innerHTML = patchLabels[display];
};

// Submit stage state to the server
StageHelper.prototype.submit = function() {
  submitSapeventForm(this.collectData(), this.formAction);
};

StageHelper.prototype.submitVisible = function() {
  this.markVisiblesAsAdded();
  submitSapeventForm(this.collectData(), this.formAction);
};

// Submit the active commit command (commit button in the page toolbar)
StageHelper.prototype.submitCommit = function() {
  switch (this.calculateActiveCommitCommand()) {
  case "selected": this.submit(); break;
  case "filtered": this.submitVisible(); break;
  default: submitSapeventForm({}, this.stageAllAction);
  }
};

StageHelper.prototype.submitPatch = function() {
  if (this.calculateActiveCommitCommand() === "filtered") {
    this.markVisiblesAsAdded();
  }
  submitSapeventForm(this.collectData(), this.patchAction);
};

// Extract data from the table
StageHelper.prototype.collectData = function() {
  var data = {};
  this.iterateStageTab(false, function(row) {
    data[this.getPlainText(row.cells[this.colIndex["name"]])] = row.cells[this.colIndex["status"]].innerText;
  });
  return data;
};

StageHelper.prototype.markVisiblesAsAdded = function() {
  this.iterateStageTab(false, function(row) {
    // TODO refactor, unify updateRow logic
    if (row.style.display === "") { // visible
      // Local rows are added, remote rows ("to remove or non-code") are removed
      this.updateRow(row, row.className === "local" ? this.STATUS.add : this.STATUS.remove);
    } else {
      this.updateRow(row, this.STATUS.reset);
    }
  });
};

// Table iteration helper
StageHelper.prototype.iterateStageTab = function(changeMode, cb /*, ...*/) {
  var restArgs = Array.prototype.slice.call(arguments, 2);
  var table    = this.dom.stageTab;
  var retTotal = 0;

  if (changeMode) {
    var scrollOffset = window.pageYOffset;

    this.dom.stageTab.style.display = "none";
  }

  for (var b = 0, bN = table.tBodies.length; b < bN; b++) {
    var tbody = table.tBodies[b];
    for (var r = 0, rN = tbody.rows.length; r < rN; r++) {
      var args   = [tbody.rows[r]].concat(restArgs);
      var retVal = cb.apply(this, args); // callback

      if (typeof retVal === "number") retTotal += retVal;
    }
  }

  if (changeMode) {
    this.dom.stageTab.style.display = "";
    window.scrollTo(0, scrollOffset);
  }

  return retTotal;
};

/**********************************************************
 * Check List Wrapper
 **********************************************************/

function CheckListWrapper(id, cbAction, cbActionOnlyMyChanges) {
  this.id                    = document.getElementById(id);
  this.cbAction              = cbAction;
  this.cbActionOnlyMyChanges = cbActionOnlyMyChanges;
  this.id.onclick            = this.onClick.bind(this);
}

CheckListWrapper.prototype.onClick = function(e) {
  // Get nodes
  e          = e || window.event;
  var target = e.target || e.srcElement;
  if (!target) return;
  if (target.tagName !== "A") { target = target.parentNode } // icon clicked
  if (target.tagName !== "A") return;
  if (target.parentNode.tagName !== "LI") return;

  var nodeA    = target;
  var nodeLi   = target.parentNode;
  var nodeIcon = target.children[0];
  if (!nodeIcon || !nodeIcon.classList.contains("icon")) return;

  // Node updates
  var option   = nodeA.innerText;
  var oldState = nodeLi.getAttribute("data-check");
  if (oldState === null) return; // no data-check attribute - non-checkbox
  // These links only toggle a filter. Following href="#" would emit a
  // popstate which the browser-back trap interprets as a request to go back.
  e.preventDefault();
  var newState = oldState !== "X";

  setIconActive(nodeIcon, newState);
  nodeLi.setAttribute("data-check", newState ? "X" : "");

  // Action callback, special handling for "Only My Changes"
  if (option === "Only my changes") {
    this.cbActionOnlyMyChanges(nodeLi.getAttribute("data-aux"), newState);

    // hide "Changed By" menu
  } else {
    this.cbAction(nodeLi.getAttribute("data-aux"), option, newState);
  }
};

/**********************************************************
 * Diff Page Logic
 **********************************************************/

// Diff helper constructor
function DiffHelper(params) {
  // DOM nodes
  this.dom = {
    diffList: document.getElementById(params.ids.diffList)
  };

  this.repoKey = this.dom.diffList.getAttribute("data-repo-key");
  if (!this.repoKey) return; // Unexpected

  this.dom.jump         = document.getElementById(params.ids.jump);
  this.dom.jump.onclick = this.onJump.bind(this);

  // Checklist wrapper
  if (document.getElementById(params.ids.filterMenu)) {
    this.checkList        = new CheckListWrapper(params.ids.filterMenu, this.onFilter.bind(this), this.onFilterOnlyMyChanges.bind(this));
    this.dom.filterButton = document.getElementById(params.ids.filterMenu).parentNode;
  }
}

// Action on jump click
DiffHelper.prototype.onJump = function(e) {
  var text = ((e.target && e.target.text) || e);
  if (!text) return;

  // Match the whole path: a file name is not a safe selector, and one path
  // can be a substring of another.
  var elFile;
  this.iterateDiffList(function(div) {
    if (!elFile && div.getAttribute("data-file") === text) elFile = div;
  });
  if (!elFile) return;

  setTimeout(function() {
    elFile.scrollIntoView();
  }, 100);
};

// Action on filter click
DiffHelper.prototype.onFilter = function(attr, target, state) {
  this.applyFilter(attr, target, state);
};

DiffHelper.prototype.onFilterOnlyMyChanges = function(username, state) {
  this.applyOnlyMyChangesFilter(username, state);
  // apply logic on Changed By list items
  document.querySelectorAll("[data-aux*=changed-by]")
    .forEach(function(item) {
      var nodeIcon = item.children[0].children[0];

      if (state === true && item.innerText !== username) {
        // hide other users
        item.style.display = "none";
        item.setAttribute("data-check", "");
      } else {
        // show current user (filter on) or all users (filter off)
        item.style.display = "";
        item.setAttribute("data-check", "X");

        if (nodeIcon) {
          setIconActive(nodeIcon, true);
        }
      }
    });
};

DiffHelper.prototype.applyOnlyMyChangesFilter = function(username, state) {
  this.onlyMyChangesUser = state ? username : null;
  // The Changed By checklist resets when this mode changes.
  this.excludedFilters = (this.excludedFilters || []).filter(function(filter) {
    return filter.attr !== "changed-by";
  });
  this.refreshFilters();
};

// Hide a diff if any unchecked option excludes it.
DiffHelper.prototype.applyFilter = function(attr, target, state) {
  this.excludedFilters = (this.excludedFilters || []).filter(function(filter) {
    return filter.attr !== attr || filter.target !== target;
  });
  if (!state) this.excludedFilters.push({ attr: attr, target: target });
  this.refreshFilters();
};

DiffHelper.prototype.refreshFilters = function() {
  var jumpListItems = Array.prototype.slice.call(document.querySelectorAll("[id*=li_jump]"));
  this.iterateDiffList(function(div) {
    var hidden = this.onlyMyChangesUser != null && div.getAttribute("data-changed-by") !== this.onlyMyChangesUser;
    hidden = hidden || (this.excludedFilters || []).some(function(filter) {
      return div.getAttribute("data-" + filter.attr) === filter.target;
    });
    div.style.display = hidden ? "none" : "";
    var dataFile = div.getAttribute("data-file");
    jumpListItems.forEach(function(item) {
      if (dataFile === item.text) item.style.display = div.style.display;
    });
  });
  this.highlightButton();
};

// Table iterator
DiffHelper.prototype.iterateDiffList = function(cb /*, ...*/) {
  var restArgs = Array.prototype.slice.call(arguments, 1);
  var diffList = this.dom.diffList;

  for (var i = 0, iN = diffList.children.length; i < iN; i++) {
    var div = diffList.children[i];
    if (div.className !== "diff") continue;
    var args = [div].concat(restArgs);
    cb.apply(this, args);// callback
  }
};

// Highlight filter button if filter is activated
DiffHelper.prototype.highlightButton = function() {
  if (!this.dom.filterButton) return;
  var active = this.onlyMyChangesUser != null || (this.excludedFilters || []).length > 0;
  if (active) {
    this.dom.filterButton.classList.add("bgorange");
  } else {
    this.dom.filterButton.classList.remove("bgorange");
  }
};

// Collapse or expand diffs
function onDiffCollapse(event) {
  var source          = event.target || event.srcElement;
  var nextDiffContent = source.parentElement.nextElementSibling;
  var hide;

  if (source.classList.contains("icon-chevron-down")) {
    source.classList.remove("icon-chevron-down");
    source.classList.add("icon-chevron-right");
    hide = true;
  } else {
    source.classList.remove("icon-chevron-right");
    source.classList.add("icon-chevron-down");
    hide = false;
  }

  hide ? nextDiffContent.classList.add("nodisplay"): nextDiffContent.classList.remove("nodisplay");
}

// Add bottom margin, so that we can scroll to the top of the last file
function addMarginBottom() {
  document.getElementsByTagName("body")[0].style.marginBottom = screen.height + "px";
}

/**********************************************************
 * Diff Page Column Selection
 **********************************************************/

function DiffColumnSelection() {
  this.selectedColumnIdx = -1;
  this.selectedTable     = null;
  //https://stackoverflow.com/questions/2749244/javascript-setinterval-and-this-solution
  document.addEventListener("mousedown", this.mousedownEventListener.bind(this));
  document.addEventListener("copy", this.copyEventListener.bind(this));
}

DiffColumnSelection.prototype.mousedownEventListener = function(e) {
  // Select text in a column of an HTML table and copy to clipboard (in DIFF view)
  // (https://stackoverflow.com/questions/6619805/select-text-in-a-column-of-an-html-table)
  // Process mousedown event for all TD elements -> apply CSS class at TABLE level.
  // (https://stackoverflow.com/questions/40956717/how-to-addeventlistener-to-multiple-elements-in-a-single-line)
  var unifiedCodeColumnIdx = 3;
  var range;

  if (e.button !== 0) return; // function is only valid for left button, not right button

  var td = e.target;

  this.selectedTable = null;
  while (td !== null && td !== undefined && td.tagName !== "TD" && td.tagName !== "TBODY") td = td.parentElement;
  if (!td || td.tagName !== "TD") return;
  var table = td.parentElement.parentElement;

  if (td.classList.contains("diff_left") || td.classList.contains("diff_right")) {
    var isLeft = td.classList.contains("diff_left");
    table.classList.remove(isLeft ? "diff_select_right" : "diff_select_left");
    table.classList.add(isLeft ? "diff_select_left" : "diff_select_right");

    // Remote-leading diffs swap the old/new cells while retaining their classes.
    // Use the actual position, which also accounts for the optional patch column.
    var splitCodeColumnIdx = td.cellIndex;
    if (window.getSelection() && this.selectedColumnIdx !== splitCodeColumnIdx) {
      // De-select to avoid effect of dragging selection in case the other column was first selected
      if (document.body.createTextRange) { // All IE but Edge
        // document.getSelection().removeAllRanges() may trigger error
        // so use this code which is equivalent but does not fail
        // (https://stackoverflow.com/questions/22914075/javascript-error-800a025e-using-range-selector)
        range = document.body.createTextRange();
        range.collapse();
        range.select();
      } else {
        document.getSelection().removeAllRanges();
      }
    }
    this.selectedColumnIdx = splitCodeColumnIdx;

  } else if (td.classList.contains("diff_unified")) {
    this.selectedColumnIdx = unifiedCodeColumnIdx;

  } else {
    this.selectedColumnIdx = -1;
  }
  if (this.selectedColumnIdx >= 0) this.selectedTable = table;
};

DiffColumnSelection.prototype.copyEventListener = function(e) {
  // Select text in a column of an HTML table and copy to clipboard (in DIFF view)
  // (https://stackoverflow.com/questions/6619805/select-text-in-a-column-of-an-html-table)
  if (e.defaultPrevented || !this.selectedTable || !this.selectedTable.contains(e.target)) return;
  var text = this.getSelectedText();
  if (text !== null) {
    // Use window.clipboardData instead of e.clipboardData
    // (https://stackoverflow.com/questions/23470958/ie-10-copy-paste-issue)
    var clipboardData = (e.clipboardData === undefined ? window.clipboardData : e.clipboardData);
    if (!clipboardData || typeof clipboardData.setData !== "function") return;
    try {
      if (clipboardData.setData("text", text) !== false) e.preventDefault();
    } catch (error) { // eslint-disable-line no-unused-vars
      // Leave native copying available if the browser denies clipboard access.
    }
  }
};

// IE's contains() accepts only elements, but selection ranges usually start and end in text nodes.
function containsNode(element, node) {
  if (node && node.nodeType !== 1) node = node.parentNode;
  return !!node && element.contains(node);
}

DiffColumnSelection.prototype.getSelectedText = function() {
  // Select text in a column of an HTML table and copy to clipboard (in DIFF view)
  // (https://stackoverflow.com/questions/6619805/select-text-in-a-column-of-an-html-table)
  if (!this.selectedTable || this.selectedColumnIdx < 0 || !window.getSelection) return null;
  var sel   = window.getSelection();
  if (!sel || !sel.rangeCount || sel.isCollapsed) return null;
  var range = sel.getRangeAt(0);
  if (!containsNode(this.selectedTable, range.startContainer) || !containsNode(this.selectedTable, range.endContainer)) return null;
  var doc   = range.cloneContents();
  var nodes = doc.querySelectorAll("tr");
  var text  = "";
  if (nodes.length === 0) {
    text = doc.textContent;
  } else {
    var newline  = "";
    var realThis = this;
    var copySide = "";
    [].forEach.call(nodes, function(tr, i) {
      var cellIdx = (i === 0 ? 0 : realThis.selectedColumnIdx);
      if (tr.cells.length > cellIdx) {
        var tdSelected = tr.cells[cellIdx];
        // decide which side to copy based on first line of selection
        if (i === 0) {
          copySide = (tdSelected.classList.contains("new") ? "new" : "old" );
        }
        // copy is interesting only for one side of code, do not copy lines which exist on other side
        if (i === 0 || copySide === "new" && !tdSelected.classList.contains("old") || copySide === "old" && !tdSelected.classList.contains("new")) {
          text += newline + tdSelected.textContent;
          // special processing for TD tag which sometimes contains newline
          // (expl: /src/ui/zabapgit_js_common.w3mi.data.js) so do not add newline again in that case.
          var lastChar = tdSelected.textContent[tdSelected.textContent.length - 1];
          if (lastChar === "\n") newline = "";
          else newline = "\n";
        }
      }
    });
  }
  return text;
};

/**********************************************************
 * Display Helper
 **********************************************************/

// Toggle display of changelog (news) and message popups
function toggleDisplay(divId) {
  var div = document.getElementById(divId);

  if (div) div.style.display = (div.style.display) ? "" : "none";
}

/**********************************************************
 * Keyboard Navigation
 **********************************************************/

function KeyNavigation() { }

KeyNavigation.prototype.onkeydown = function(event) {
  if (event.defaultPrevented || event.ctrlKey || event.altKey || event.metaKey) return;

  // navigate with arrows through list items and support pressing links with enter and space
  var isHandled = false;
  if (event.key === "Enter" || event.key === " ") {
    isHandled = this.onEnterOrSpace();
  } else if (gKeyboard.getVerticalArrow(event) === 1) {
    isHandled = this.onArrowDown();
  } else if (gKeyboard.getVerticalArrow(event) === -1) {
    isHandled = this.onArrowUp();
  } else if (event.key === "Backspace") {
    isHandled = this.onBackspace();
  }

  if (isHandled) event.preventDefault();
};

KeyNavigation.prototype.onEnterOrSpace = function() {
  if (document.activeElement.nodeName !== "A") return;
  var anchor = document.activeElement;

  if (anchor.href.replace(/#$/, "") === document.location.href.replace(/#$/, "")
    && !anchor.onclick
    && anchor.parentElement
    && anchor.parentElement.nodeName === "LI") {
    anchor.parentElement.classList.toggle("force-nav-hover");
  } else {
    anchor.click();
  }
  return true;
};

KeyNavigation.prototype.focusListItem = function(li) {
  var anchor = li.firstElementChild;
  if (!anchor || anchor.nodeName !== "A") return false;
  anchor.focus();
  return true;
};

KeyNavigation.prototype.closeDropdown = function(dropdownLi) {
  dropdownLi.classList.remove("force-nav-hover");
  if (dropdownLi.firstElementChild.nodeName === "A") dropdownLi.firstElementChild.focus();
  return true;
};

KeyNavigation.prototype.onBackspace = function() {
  var activeElement = document.activeElement;

  // Detect opened subsequent dropdown
  if (activeElement.nodeName === "A"
    && activeElement.parentElement
    && activeElement.parentElement.nodeName === "LI"
    && activeElement.parentElement.classList.contains("force-nav-hover")) {
    return this.closeDropdown(activeElement.parentElement);
  }

  // Detect opened parent dropdown
  if (activeElement.nodeName === "A"
    && activeElement.parentElement
    && activeElement.parentElement.nodeName === "LI"
    && activeElement.parentElement.parentElement
    && activeElement.parentElement.parentElement.nodeName === "UL"
    && activeElement.parentElement.parentElement.parentElement
    && activeElement.parentElement.parentElement.parentElement.nodeName === "LI"
    && activeElement.parentElement.parentElement.parentElement.classList.contains("force-nav-hover")) {
    return this.closeDropdown(activeElement.parentElement.parentElement.parentElement);
  }
};

KeyNavigation.prototype.onArrowDown = function() {
  var activeElement = document.activeElement;

  // Start of dropdown list: LI > selected A :: UL > LI > A
  if (activeElement.nodeName === "A"
    && activeElement.parentElement
    && activeElement.parentElement.nodeName === "LI"
    && activeElement.parentElement.classList.contains("force-nav-hover") // opened dropdown
    && activeElement.nextElementSibling
    && activeElement.nextElementSibling.nodeName === "UL"
    && activeElement.nextElementSibling.firstElementChild
    && activeElement.nextElementSibling.firstElementChild.nodeName === "LI") {
    return this.focusListItem(activeElement.nextElementSibling.firstElementChild);
  }

  // Next item of dropdown list: ( LI > selected A ) :: LI > A
  if (activeElement.nodeName === "A"
    && activeElement.parentElement
    && activeElement.parentElement.nodeName === "LI"
    && activeElement.parentElement.nextElementSibling
    && activeElement.parentElement.nextElementSibling.nodeName === "LI") {
    return this.focusListItem(activeElement.parentElement.nextElementSibling);
  }
};

KeyNavigation.prototype.onArrowUp = function() {
  var activeElement = document.activeElement;

  // Prev item of dropdown list: ( LI > selected A ) <:: LI > A
  if (activeElement.nodeName === "A"
    && activeElement.parentElement
    && activeElement.parentElement.nodeName === "LI"
    && activeElement.parentElement.previousElementSibling
    && activeElement.parentElement.previousElementSibling.nodeName === "LI") {
    return this.focusListItem(activeElement.parentElement.previousElementSibling);
  }
};

KeyNavigation.prototype.getHandler = function() {
  return this.onkeydown.bind(this);
};

// this function enables the navigation with arrows through list items (li)
// e.g. in dropdown menus
function enableArrowListNavigation() {
  gKeyboard.on("keydown", gKeyboard.order.menus, new KeyNavigation().getHandler());
}

function isSelectableRadio(radio) {
  var label = radio.nextElementSibling;
  return !radio.disabled && !(label && label.style && label.style.display === "none");
}

// Picklists hide their radio buttons behind labels, so native radio keyboard
// navigation cannot reach them. Move the checked state without clicking: a
// selection must never submit the form until the user chooses it.
// The selected entry has the focus, Ctrl+F goes to the search field. That one
// keeps the focus while the arrow keys move the selection.
// eslint-disable-next-line no-unused-vars
function enablePicklistNavigation() {
  var picklist = document.querySelector(".picklist");
  if (!picklist) return;
  var radios = picklist.querySelectorAll('input[type="radio"]');
  if (!radios.length) return;

  // The list is one Tab stop. Arrows move within it; Tab goes to Choose
  // and Back instead of visiting every entry.
  function updateTabStop(selected) {
    for (var i = 0; i < radios.length; i++) {
      radios[i].nextElementSibling.setAttribute("tabindex", radios[i] === selected ? "0" : "-1");
    }
  }
  var initial;
  for (var i = 0; i < radios.length; i++) {
    if (!radios[i].disabled && (!initial || radios[i].checked)) initial = radios[i];
  }
  updateTabStop(initial);

  var search     = document.getElementById("picklist-search");
  var noMatch    = document.getElementById("picklist-no-match");
  var lastQuery  = search ? search.value : "";
  var sizeLocked = false;
  // Snapshot the label texts before link hints can append hint codes into them
  var texts = [];
  for (var t = 0; t < radios.length; t++) {
    texts.push(radios[t].nextElementSibling.textContent.toLowerCase());
  }

  function hasSelection() {
    for (var i = 0; i < radios.length; i++) {
      if (radios[i].checked && isSelectableRadio(radios[i])) return true;
    }
    return false;
  }

  // Show the entries containing all words of the search, in any order. The first
  // one gets selected: an entry which is not visible must never be chosen.
  function applySearch() {
    if (search.value === lastQuery) return;
    lastQuery = search.value;

    var words = search.value.toLowerCase().split(/\s+/);
    if (!sizeLocked) {
      sizeLocked = true;
      var list = radios[0].parentNode;
      while (list !== picklist && !list.classList.contains("radio-container")) list = list.parentNode;
      list.style.boxSizing = "border-box";
      list.style.minWidth  = list.offsetWidth + "px";
      // Keep the height inside a centered popup so it does not jump while typing,
      // capped to the viewport so long lists do not leave the buttons off-screen.
      var modal = document.getElementById("modal");
      if (modal && modal.contains(picklist)) {
        var viewport    = window.innerHeight || document.documentElement.clientHeight;
        var modalHeight = modal.scrollHeight || picklist.offsetHeight || list.offsetHeight;
        var chrome      = Math.max(0, modalHeight - list.offsetHeight);
        var maxHeight   = viewport ? Math.max(0, viewport - chrome) : list.offsetHeight;
        var minHeight   = Math.min(list.offsetHeight, maxHeight);
        if (minHeight > 0) list.style.minHeight = minHeight + "px";
      }
      if (noMatch) list.appendChild(noMatch);
    }

    var first, hasMatch = false;
    for (var i = 0; i < radios.length; i++) {
      var label   = radios[i].nextElementSibling;
      var isMatch = words.every(function(word) { return texts[i].indexOf(word) !== -1 });
      label.style.display = isMatch ? "" : "none";
      radios[i].checked   = false;
      if (isMatch) hasMatch = true;
      if (!first && isSelectableRadio(radios[i])) first = radios[i];
    }
    if (first) first.checked = true;
    updateTabStop(first);
    if (noMatch) noMatch.style.display = hasMatch ? "none" : "";
  }

  if (search) {
    search.addEventListener("input", applySearch);
    if (initial) initial.nextElementSibling.focus();
  }

  // Capture before the WebGUI command handler and for non-bubbling clicks
  // from link hints. Enter acts on the focused label, so keep it in sync.
  var main = picklist.querySelector(".main");
  picklist.addEventListener("click", function(event) {
    if (search && main && main.contains(event.target) && !hasSelection()) {
      event.preventDefault();
      event.stopPropagation();
      return;
    }
    for (var i = 0; i < radios.length; i++) {
      if (event.target === radios[i] && isSelectableRadio(radios[i])) {
        updateTabStop(radios[i]);
        radios[i].nextElementSibling.focus();
        return;
      }
    }
  }, true);

  gKeyboard.on("keydown", gKeyboard.order.page, function(event) {
    if (event.defaultPrevented || event.altKey || event.metaKey || event.shiftKey
      || CommandPalette.isVisible()) return;
    var active = document.activeElement;
    var modal = document.getElementById("modal");
    if (modal && !modal.contains(picklist)) return;
    if (event.ctrlKey) {
      if (search && (event.key === "f" || event.key === "F")) {
        event.preventDefault(); // instead of the search of the browser
        search.focus();
        search.select();
      }
      return;
    }
    // In-page picklists may open while the focus is still on the page behind
    // them. Editing fields and other controls keep their own keys.
    var isSearching = Boolean(search) && active === search;
    if (!isSearching && gKeyboard.isTakenByField(active, true) || active && active.nodeName === "BUTTON") return;
    if (active && active.nodeName !== "BODY" && !picklist.contains(active) && !modal) return;

    var offset = gKeyboard.getVerticalArrow(event);
    if (offset) {
      var enabled = [], selected = -1;
      for (var j = 0; j < radios.length; j++) {
        if (!isSelectableRadio(radios[j])) continue;
        if (radios[j].checked) selected = enabled.length;
        enabled.push(radios[j]);
      }
      if (!enabled.length) return;
      var index = selected < 0 ? (offset > 0 ? 0 : enabled.length - 1)
        : Math.max(0, Math.min(enabled.length - 1, selected + offset));
      var radio = enabled[index];
      radio.checked = true;
      updateTabStop(radio);
      var label = radio.nextElementSibling;
      if (!isSearching) label.focus(); // stay in the search field to continue typing
      scrollRowIntoView(label);
      event.preventDefault();
    } else if (event.key === "Enter" && isSearching) {
      event.preventDefault();
      if (!event.repeat && hasSelection()) picklist.querySelector(".main").click();
    } else if (event.key === "Enter" && active && active.nodeName === "LABEL") {
      // Tab can focus a label without selecting its radio first.
      var focusedRadio = document.getElementById(active.getAttribute("for"));
      if (!focusedRadio || focusedRadio.disabled) return;
      focusedRadio.checked = true;
      updateTabStop(focusedRadio);
      event.preventDefault();
      // WebGUI renders Choose as a link that submits the form payload;
      // desktop controls render it as a submit input. Click the rendered
      // command so both use the same routing as a mouse click.
      if (!event.repeat) picklist.querySelector(".main").click();
    } else if (event.key === " " && active && active.nodeName === "LABEL") {
      event.preventDefault();
      active.click();
    }
  });
}

/**********************************************************
 * Link Hints (Vimium-like)
 **********************************************************/

function LinkHints(linkHintHotKey) {
  this.linkHintHotKey    = linkHintHotKey;
  this.areHintsDisplayed = false;
  this.pendingPath       = ""; // already typed code prefix
  this.hintsMap          = null; // deployed on each activation, the DOM changes after load
  this.activatedDropdown = null;
  this.yankModeActive    = false;
}

LinkHints.prototype.getHintStartValue = function(targetsCount) {
  // e.g. if we have 89 tooltips we start from 10
  //      if we have 90 tooltips we start from 100
  //      if we have 900 tooltips we start from 1000
  var
    baseLength          = Math.pow(10, targetsCount.toString().length - 1),
    maxHintStringLength = (targetsCount + baseLength).toString().length;
  return Math.pow(10, maxHintStringLength - 1);
};

LinkHints.prototype.isDisabled = function(element) {
  // :disabled also covers controls inside disabled fieldsets.
  var matches = element.matches || element.msMatchesSelector;
  return element.disabled || (matches && matches.call(element, ":disabled"));
};

LinkHints.prototype.deployHintContainers = function() {

  // The page behind an open modal is not interactive. Scope hint discovery
  // to the modal, including numbering and copy-mode targets.
  var root        = document.getElementById("modal") || document;
  var hintTargets = root.querySelectorAll("a, input, textarea, i");
  var codeCounter = this.getHintStartValue(hintTargets.length);
  var hintsMap    = { first: codeCounter };

  // <span class="link-hint" data-code="123">
  //   <span class="pending">12</span><span>3</span>
  // </span>
  for (var i = 0, N = hintTargets.length; i < N; i++) {
    // skip hidden fields and picklist radios whose label was filtered out
    if (hintTargets[i].type === "hidden" || this.isDisabled(hintTargets[i])) {
      continue;
    }
    if (hintTargets[i].type === "radio" && !isSelectableRadio(hintTargets[i])) {
      continue;
    }

    var hint = {};

    hint.container     = document.createElement("span");
    hint.pendingSpan   = document.createElement("span");
    hint.remainingSpan = document.createElement("span");
    hint.parent        = hintTargets[i];
    hint.code          = codeCounter.toString();

    hint.container.appendChild(hint.pendingSpan);
    hint.container.appendChild(hint.remainingSpan);

    hint.pendingSpan.classList.add("pending");
    hint.container.classList.add("link-hint");
    if (hint.parent.nodeName === "INPUT" || hint.parent.nodeName === "TEXTAREA") {
      hint.container.classList.add("link-hint-input");
    } else if (hint.parent.nodeName === "A") {
      hint.container.classList.add("link-hint-a");
    } else if (hint.parent.nodeName === "I" && hint.parent.classList.contains("cursor-pointer")) {
      hint.container.classList.add("link-hint-i");
    } else {
      continue;
    }

    hint.container.classList.add("nodisplay"); // hide by default
    hint.container.dataset.code = codeCounter.toString(); // not really needed, more for debug

    if (hintTargets[i].nodeName === "INPUT" || hintTargets[i].nodeName === "TEXTAREA") {
      // does not work if inside the input node
      if (hintTargets[i].type === "checkbox" || hintTargets[i].type === "radio") {
        if (hintTargets[i].nextElementSibling && hintTargets[i].nextElementSibling.nodeName === "LABEL") {
          // insert at end of label
          hintTargets[i].nextElementSibling.appendChild(hint.container);
        } else {
          // inserting right after
          hintTargets[i].insertAdjacentElement("afterend", hint.container);
        }
      } else {
        // inserting right after
        hintTargets[i].insertAdjacentElement("afterend", hint.container);
      }
    } else {
      hintTargets[i].appendChild(hint.container);
    }
    hintsMap[codeCounter++] = hint;
  }

  hintsMap.last = codeCounter - 1;
  return hintsMap;
};

LinkHints.prototype.removeHintContainers = function() {
  if (!this.hintsMap) return;
  for (var i = this.hintsMap.first; i <= this.hintsMap.last; i++) {
    var container = this.hintsMap[i].container;
    if (container.parentNode) container.parentNode.removeChild(container);
  }
  this.hintsMap = null;
};

LinkHints.prototype.getHandler = function() {
  return this.handleKey.bind(this);
};

LinkHints.prototype.handleKey = function(event) {
  if (event.defaultPrevented || event.ctrlKey || event.altKey || event.metaKey || gKeyboard.isTyping()) {
    return;
  }

  if (event.key === "y") {
    this.yankModeActive = !this.yankModeActive;
  }

  if (event.key === this.linkHintHotKey) {

    // on user hide hints, close an opened dropdown too
    if (this.areHintsDisplayed && this.activatedDropdown) this.closeActivatedDropdown();
    if (this.areHintsDisplayed) this.yankModeActive = false;

    this.pendingPath = "";
    if (!this.areHintsDisplayed) {
      // redeploy on each activation to catch links created or rewritten
      // after page load (e.g. stage table commands, filtered file names)
      this.removeHintContainers();
      this.hintsMap = this.deployHintContainers();
    }
    this.displayHints(!this.areHintsDisplayed);

  } else if (this.areHintsDisplayed) {

    // the user tries to reach a hint - the key is consumed here, so page
    // shortcuts listening after us must not act on it as well
    event.preventDefault();
    this.pendingPath += event.key;

    var hint = this.hintsMap[this.pendingPath];

    if (hint) { // we are there, we have a fully specified tooltip. Let us activate or yank it
      this.displayHints(false);
      if (this.yankModeActive) {
        var yankText = this.getYankText(hint.parent);
        // The backend rejects an empty clipboard with an error popup
        if (yankText) submitSapeventForm({ clipboard: yankText }, "clipboard");
        this.yankModeActive = false;
      } else {
        this.hintActivate(hint);
      }
    } else {
      // we are not there yet, but let us filter the link so that only
      // the partially matched are shown
      var visibleHints = this.filterHints();
      if (!visibleHints) {
        this.displayHints(false);
        this.yankModeActive = false;
        if (this.activatedDropdown) this.closeActivatedDropdown();
      }
    }
  }
};

// The text a yanked hint copies: what the element shows. A field shows its
// value and has no child nodes at all; a link can start with an icon, so its
// first child is not necessarily its text; an icon-only element falls back to
// its tooltip.
LinkHints.prototype.getYankText = function(element) {
  if (element.nodeName === "INPUT" || element.nodeName === "TEXTAREA") {
    return element.value || "";
  }
  return getTextWithoutLinkHints(element).trim() || element.title || "";
};

LinkHints.prototype.closeActivatedDropdown = function() {
  if (!this.activatedDropdown) return;
  this.activatedDropdown.classList.remove("force-nav-hover");
  this.activatedDropdown = null;
};

// Are hints displayed, i.e. is the user typing a hint code? Page shortcuts
// registered before the link hints cannot rely on the key being marked as
// consumed. A page has at most one LinkHints instance (activateLinkHints).
LinkHints.areHintsDisplayed = false;
LinkHints.instance          = null;

// Hide the hints as pressing the hint key again does, and drop what a hint code
// typed so far, the yank mode and a dropdown the hints opened.
LinkHints.prototype.hide = function() {
  if (!this.areHintsDisplayed) return;
  if (this.activatedDropdown) this.closeActivatedDropdown();
  this.yankModeActive = false;
  this.pendingPath    = "";
  this.displayHints(false);
};

LinkHints.prototype.displayHints = function(isActivate) {
  this.areHintsDisplayed      = isActivate;
  LinkHints.areHintsDisplayed = isActivate;
  for (var i = this.hintsMap.first; i <= this.hintsMap.last; i++) {
    var hint = this.hintsMap[i];
    if (isActivate) {
      hint.container.classList.remove("nodisplay");
      hint.pendingSpan.innerText   = "";
      hint.remainingSpan.innerText = hint.code;
    } else {
      hint.container.classList.add("nodisplay");
    }
  }
};

LinkHints.prototype.hintActivate = function(hint) {
  // A control may have become disabled since the hints were deployed.
  if (this.isDisabled(hint.parent)) return;

  if (hint.parent.nodeName === "A"
    // hint.parent.href doesn`t have a # at the end while accessing dropdowns the first time.
    // Seems like a idiosyncrasy of SAP GUI`s IE. So let`s ignore the last character.
    && (hint.parent.href.substr(0, hint.parent.href.length - 1) === document.location.href)// href is #
    && !hint.parent.onclick // no handler
    && hint.parent.parentElement && hint.parent.parentElement.nodeName === "LI") {
    // probably it is a dropdown ...
    this.activatedDropdown = hint.parent.parentElement;
    this.activatedDropdown.classList.toggle("force-nav-hover");
    hint.parent.focus();
  } else if (hint.parent.type === "checkbox") {
    this.toggleCheckbox(hint);
  } else if (hint.parent.type === "radio") {
    this.toggleRadioButton(hint);
  } else if (hint.parent.type === "submit" || hint.parent.type === "button") {
    clickSapEvent(hint.parent);
  } else if (hint.parent.nodeName === "INPUT" || hint.parent.nodeName === "TEXTAREA") {
    hint.parent.focus();
  } else {
    clickSapEvent(hint.parent);
    if (this.activatedDropdown) this.closeActivatedDropdown();
  }
};

LinkHints.prototype.toggleCheckbox = function(hint) {
  var checked = hint.parent.checked;
  this.triggerClickHandler(hint.parent.parentElement);
  if (checked === hint.parent.checked) {
    // fallback if no handler is registered
    hint.parent.checked = !hint.parent.checked;
  }
};

LinkHints.prototype.toggleRadioButton = function(hint) {
  this.triggerClickHandler(hint.parent);
};

LinkHints.prototype.triggerClickHandler = function(el) {
  // ensures that onclick handler is executed
  // https://stackoverflow.com/questions/41981509/trigger-an-event-when-a-checkbox-is-changed-programmatically-via-javascript
  var event = document.createEvent("HTMLEvents");
  event.initEvent("click", false, true);
  el.dispatchEvent(event);
};

LinkHints.prototype.filterHints = function() {
  var visibleHints = 0;
  for (var i = this.hintsMap.first; i <= this.hintsMap.last; i++) {
    var hint = this.hintsMap[i];
    if (i.toString().startsWith(this.pendingPath)) {
      hint.pendingSpan.innerText   = this.pendingPath;
      hint.remainingSpan.innerText = hint.code.substring(this.pendingPath.length);
      // hint.container.classList.remove("nodisplay"); // for backspace
      visibleHints++;
    } else {
      hint.container.classList.add("nodisplay");
    }
  }
  return visibleHints;
};

// Text content of an element without the codes of the link hints injected
// into it (deployHintContainers appends them to links, their labels included)
function getTextWithoutLinkHints(element) {
  var clone = element.cloneNode(true);
  var hints = clone.querySelectorAll("span.link-hint");
  for (var i = hints.length - 1; i >= 0; i--) {
    hints[i].parentNode.removeChild(hints[i]);
  }
  return clone.textContent;
}

function activateLinkHints(linkHintHotKey) {
  if (!linkHintHotKey) return;
  var oLinkHint = new LinkHints(linkHintHotKey);
  LinkHints.instance = oLinkHint;
  gKeyboard.on("keypress", gKeyboard.order.linkHints, oLinkHint.getHandler());
  closeOverlaysOnEscape();
}

// Escape closes what the page itself opened: the command palettes and the link
// hints (on keydown: the link hints listen to keypress, which Chrome and Edge do
// not send for Escape). On the Edge control and on WebGUI only: SAP GUI for Java
// takes Escape itself whatever the page does with it, and leaves the page. Not
// on the IE control, where this was never tried.
//
// keypress and keyup of that press are cancelled as well: on the Edge control,
// an Escape keyup that reaches SAP GUI leaves abapGit.
//
// Registered by the link hints and by every palette, so once per page.
var gOverlaysCloseOnEscape = false;

function closeOverlaysOnEscape() {
  if (gOverlaysCloseOnEscape || (!gEnv.isWebGui && gEnv.browserControl !== "Edge")) return;
  gOverlaysCloseOnEscape = true;

  var isClosing = false;

  function onEscape(event) {
    var isEscape = event.key === "Escape" || event.key === "Esc" || (event.keyCode || event.which) === 27;
    if (!isEscape) return;

    if (event.type === "keydown") {
      var hints = LinkHints.instance;
      isClosing = CommandPalette.isVisible() || Boolean(hints && hints.areHintsDisplayed);
      if (!isClosing) return;
      CommandPalette.instances.forEach(function(palette) {
        if (palette.elements.palette.style.display !== "none") palette.toggleDisplay(false);
      });
      if (hints) hints.hide();
    }
    if (!isClosing) return;
    event.preventDefault();
    if (event.type === "keyup") isClosing = false;
  }

  ["keydown", "keypress", "keyup"].forEach(function(type) {
    gKeyboard.on(type, gKeyboard.order.linkHints, onEscape);
  });
}

/**********************************************************
 * Hotkeys
 **********************************************************/

function Hotkeys(oKeyMap) {
  this.oKeyMap = oKeyMap || {};

  // these are the hotkeys provided by the backend
  Object.keys(this.oKeyMap).forEach(function(sKey) {

    var action = this.oKeyMap[sKey];

    // add a tooltip/title with the hotkey, currently only sapevents are supported
    findHotkeyElements(action).forEach(function(elAnchor) {
      elAnchor.title = elAnchor.title + " [" + Hotkeys.formatKeyForDisplay(sKey) + "]";
    });

    // We replace the actions with callback functions to unify
    // the hotkey execution
    this.oKeyMap[sKey] = function(oEvent) {

      // The helper object of the page, if it has one: the diff, stage and
      // repository overview pages create it as gHelper
      var pageHelper = (window.gHelper || {});

      // We have either a js function on this
      if (this[action]) {
        this[action].call(this);
        return;
      }

      // Or a method of the page helper (e.g. submitCommit on the stage page)
      if (pageHelper[action]) {
        pageHelper[action].call(pageHelper);
        return;
      }

      // Or a global function
      if (window[action] && typeof (window[action]) === "function") {
        window[action].call(this);
        return;
      }

      // Or a SAP event element (anchor / submit input) rendered on the page.
      // Click it so the browser control routes the event: on WebGUI ITS has
      // rewritten the href/formaction, so we must trigger the real element
      // rather than rebuild the sapevent URL. Clicking also preserves any
      // getdata the element carries (e.g. "...?key=<repo>").
      var elSapEvent = findSapEventElement(action);
      if (elSapEvent) {
        // An action hidden for the selected repository must not run by hotkey either
        if (isActionLinkEnabled(elSapEvent)) clickSapEvent(elSapEvent);
        oEvent.preventDefault();
        return;
      }

    };

  }.bind(this));
}

// The elements which get the hotkey as tooltip. An action link of the repository
// overview acts on the selected repository, so links with the same action in the
// table rows (e.g. the branch name) are not what the hotkey triggers.
function findHotkeyElements(action) {
  var elements = findSapEventElements(action);
  var target   = findSapEventElement(action);
  if (!target || !target.classList.contains("action_link")) return elements;
  return elements.filter(function(el) { return el.classList.contains("action_link") });
}

Hotkeys.prototype.showHotkeys = function() {
  var elHotkeys = document.querySelector("#hotkeys");

  if (elHotkeys) {
    elHotkeys.style.display = (elHotkeys.style.display) ? "" : "none";
  }
};

Hotkeys.prototype.onkeydown = function(oEvent) {
  if (oEvent.defaultPrevented || oEvent.altKey || oEvent.metaKey) {
    return;
  }

  var sKey = oEvent.key || String.fromCharCode(oEvent.keyCode);
  // Ctrl+Shift+Enter submits a patch even while editing its comment or body. Handle
  // it on keydown only: some controls also emit keypress, causing two submits.
  if (oEvent.ctrlKey) {
    if (sKey !== "Enter" || !oEvent.shiftKey || oEvent.type !== "keydown" || oEvent.repeat) return;
    if (CommandPalette.isVisible()) return;
    sKey = "^Shift+" + sKey;
  }

  if (gKeyboard.isTyping()) {
    var activeForm = document.activeElement.form;
    if (sKey !== "^Shift+Enter" || !activeForm || activeForm.id !== "commit-form") return;
  }

  var fnHotkey = this.oKeyMap[sKey];

  if (fnHotkey) {
    fnHotkey.call(this, oEvent);
  }
};

// ctrl-modified keys are denoted with a leading "^" (e.g. "^p"), spell it out for the help sheet
// an array of keys means "any of them" and is displayed as "F1 / ctrl+p"
Hotkeys.formatKeyForDisplay = function(key) {
  if (Array.isArray(key)) {
    return key.map(function(singleKey) { return Hotkeys.formatKeyForDisplay(singleKey) }).join(" / ");
  }
  return (key[0] === "^") ? "Ctrl+" + key.substring(1) : key;
};

Hotkeys.addHotkeyToHelpSheet = function(key, description) {
  var hotkeysUl = document.querySelector("#hotkeys ul.hotkeys");
  if (!hotkeysUl) return;

  var li        = document.createElement("li");
  var spanId    = document.createElement("span");
  var spanDescr = document.createElement("span");

  spanId.className    = "key-id";
  spanId.innerText    = Hotkeys.formatKeyForDisplay(key);
  spanDescr.className = "key-descr";
  spanDescr.innerText = description;
  li.appendChild(spanId);
  li.appendChild(spanDescr);

  hotkeysUl.appendChild(li);
};

function setKeyBindings(oKeyMap) {
  var oHotkeys = new Hotkeys(oKeyMap);

  gKeyboard.on("keypress", gKeyboard.order.hotkeys, oHotkeys.onkeydown.bind(oHotkeys));
  gKeyboard.on("keydown", gKeyboard.order.hotkeys, function(event) {
    if (event.ctrlKey) oHotkeys.onkeydown(event);
  });
  setTimeout(function() {
    var div                     = document.getElementById("hotkeys-hint");
    if  (div) div.style.opacity = 0.2;
  }, 4900);
  setTimeout(function() { toggleDisplay("hotkeys-hint") }, 5000);
}

/**********************************************************
 * Patch Logic (git add -p)
 **********************************************************/

/*
  We have three type of cascading checkboxes.
  Which means that by clicking a file or section checkbox all corresponding line checkboxes are checked.

  The id of the checkbox indicates its semantics and its membership.
*/

/*
  1) file links

      example id of file link

      patch_file_zcl_abapgit_user_exit.clas.abap
      \________/ \_____________________________/
          |                   |
          |                   |____ file name
          |
          |
          |
      constant prefix
*/

function PatchFile(sId) {
  var oRegex = new RegExp("(" + this.ID + ")_(.*$)");
  var oMatch = sId.match(oRegex);

  this.id        = sId;
  this.prefix    = oMatch[1];
  this.file_name = oMatch[2];
}

PatchFile.prototype.ID = "patch_file";

/*
  2) section links within a file

      example id of section link

      patch_section_zcl_abapgit_user_exit.clas.abap_1
      \___________/ \_____________________________/ ^
            |                   |                   |
            |               file name               |
            |                                       |
            |                                       ------ section
            |
      constant prefix
*/

function PatchSection(sId) {
  var oRegex = new RegExp("(" + this.ID + ")_(.*)_(\\d+$)");
  var oMatch = sId.match(oRegex);

  this.id        = sId;
  this.prefix    = oMatch[1];
  this.file_name = oMatch[2];
  this.section   = oMatch[3];
}

PatchSection.prototype.ID = "patch_section";

/*
  3) line links within a section

      example id of line link

      patch_line_zcl_abapgit_user_exit.clas.abap_1_25
      \________/ \_____________________________/ ^  ^
            ^                  ^                 |  |
            |                  |                 |  ------- line number
            |               file name            |
            |                                 section
            |
            |
      constant prefix
*/

function PatchLine() { }

PatchLine.prototype.ID = "patch_line";

function Patch() { }

Patch.prototype.ID = {
  STAGE: "stage"
};

Patch.prototype.ACTION = {
  PATCH_STAGE  : "patch_stage",
  REFRESH_LOCAL: "refresh_local",
  REFRESH_ALL  : "refresh_all"
};

Patch.prototype.escape = function(sFileName) {
  return sFileName
    .replace(/\./g, "\\.")
    .replace(/#/g, "\\#");
};

Patch.prototype.preparePatch = function() {
  this.registerClickHandlerForFiles();
  this.registerClickHandlerForSections();
  this.registerClickHandlerForLines();
};

Patch.prototype.buildSelectorInputStartsWithId = function(sId) {
  return "input[id^='" + sId + "']";
};

Patch.prototype.registerClickHandlerForFiles = function() {
  this.registerClickHandlerForSelectorParent(this.buildSelectorInputStartsWithId(PatchFile.prototype.ID), this.onClickFileCheckbox);
};

Patch.prototype.registerClickHandlerForSections = function() {
  this.registerClickHandlerForSelectorParent(this.buildSelectorInputStartsWithId(PatchSection.prototype.ID), this.onClickSectionCheckbox);
};

Patch.prototype.registerClickHandlerForLines = function() {
  this.registerClickHandlerForSelectorParent(this.buildSelectorInputStartsWithId(PatchLine.prototype.ID), this.onClickLineCheckbox);
};

Patch.prototype.registerClickHandlerForSelectorParent = function(sSelector, fnCallback) {
  var elAll = document.querySelectorAll(sSelector);

  [].forEach.call(elAll, function(elem) {
    elem.parentElement.addEventListener("click", fnCallback.bind(this));
  }.bind(this));
};

Patch.prototype.getAllLineCheckboxesForFile = function(oFile) {
  return this.getAllLineCheckboxesForId(oFile.id, PatchFile.prototype.ID);
};

Patch.prototype.getAllSectionCheckboxesForFile = function(oFile) {
  return this.getAllSectionCheckboxesForId(oFile.id, PatchFile.prototype.ID);
};

Patch.prototype.getAllLineCheckboxesForSection = function(oSection) {
  return this.getAllLineCheckboxesForId(oSection.id, PatchSection.prototype.ID);
};

Patch.prototype.getAllLineCheckboxesForId = function(sId, sIdPrefix) {
  return this.getAllCheckboxesForId(sId, sIdPrefix, PatchLine.prototype.ID);
};

Patch.prototype.getAllSectionCheckboxesForId = function(sId, sIdPrefix) {
  return this.getAllCheckboxesForId(sId, sIdPrefix, PatchSection.prototype.ID);
};

Patch.prototype.getAllCheckboxesForId = function(sId, sIdPrefix, sNewIdPrefix) {
  var oRegex = new RegExp("^" + sIdPrefix);

  sId = sId.replace(oRegex, sNewIdPrefix) + "_";
  return document.querySelectorAll(this.buildSelectorInputStartsWithId(this.escape(sId)));
};

Patch.prototype.getToggledCheckbox = function(oEvent) {
  var elCheckbox;

  // We have either an input element or any element with input child
  // in the latter case we have to toggle the checkbox manually
  if (oEvent.srcElement.nodeName === "INPUT") {
    elCheckbox = oEvent.srcElement;
  } else {
    elCheckbox = this.toggleCheckbox(oEvent.srcElement.querySelector("INPUT"));
  }

  return elCheckbox;
};

Patch.prototype.toggleCheckbox = function(elCheckbox) {
  elCheckbox.checked = !elCheckbox.checked;
  return elCheckbox;
};

Patch.prototype.onClickFileCheckbox = function(oEvent) {
  var elCheckbox                   = this.getToggledCheckbox(oEvent);
  var oFile                        = new PatchFile(elCheckbox.id);
  var elAllLineCheckboxesOfFile    = this.getAllLineCheckboxesForFile(oFile);
  var elAllSectionCheckboxesOfFile = this.getAllSectionCheckboxesForFile(oFile);

  [].forEach.call(elAllLineCheckboxesOfFile, function(elem) {
    elem.checked = elCheckbox.checked;
  }.bind(this));

  [].forEach.call(elAllSectionCheckboxesOfFile, function(elem) {
    elem.checked = elCheckbox.checked;
  }.bind(this));
};

Patch.prototype.onClickSectionCheckbox = function(oEvent) {
  var elSrcElement = this.getToggledCheckbox(oEvent);
  var oSection     = new PatchSection(elSrcElement.id);
  this.clickAllLineCheckboxesInSection(oSection, elSrcElement.checked);
};

Patch.prototype.onClickLineCheckbox = function(oEvent) {
  this.getToggledCheckbox(oEvent);
};

Patch.prototype.clickAllLineCheckboxesInSection = function(oSection, bChecked) {
  var elAllLineCheckboxesOfSection = this.getAllLineCheckboxesForSection(oSection);

  [].forEach.call(elAllLineCheckboxesOfSection, function(elem) {
    elem.checked = bChecked;
  }.bind(this));
};

Patch.prototype.registerStagePatch = function() {
  var elStage        = document.querySelector("#" + this.ID.STAGE);
  var REFRESH_PREFIX = "refresh";

  elStage.addEventListener("click", this.submitPatch.bind(this, this.ACTION.PATCH_STAGE));

  var aRefresh = document.querySelectorAll("[id*=" + REFRESH_PREFIX + "]");
  [].forEach.call(aRefresh, function(el) {
    el.addEventListener("click", memorizeScrollPosition(this.submitPatch.bind(this, el.id)).bind(this));
  }.bind(this));

  // for hotkeys
  window.stagePatch = function() {
    this.submitPatch(this.ACTION.PATCH_STAGE);
  }.bind(this);

  window.refreshLocal = memorizeScrollPosition(function() {
    this.submitPatch(this.ACTION.REFRESH_LOCAL);
  }.bind(this));

  window.refreshAll = memorizeScrollPosition(function() {
    this.submitPatch(this.ACTION.REFRESH_ALL);
  }.bind(this));
};

Patch.prototype.submitPatch = function(action) {
  // Collect add and remove info and submit to backend
  var aAddPatch    = this.collectElementsForCheckboxId(PatchLine.prototype.ID, true);
  var aRemovePatch = this.collectElementsForCheckboxId(PatchLine.prototype.ID, false);

  submitSapeventForm({ add: aAddPatch, remove: aRemovePatch }, action, "post");
};

Patch.prototype.collectElementsForCheckboxId = function(sId, bChecked) {
  var sSelector = this.buildSelectorInputStartsWithId(sId);

  return [].slice.call(document.querySelectorAll(sSelector))
    .filter(function(elem) {
      return (elem.checked === bChecked);
    }).map(function(elem) {
      return elem.id;
    });
};

function preparePatch() {
  var oPatch = new Patch();
  oPatch.preparePatch();
}

function registerStagePatch() {
  var oPatch = new Patch();
  oPatch.registerStagePatch();
}

/**********************************************************
 * Command Palette (F1)
 **********************************************************/

// fuzzy match helper
// return non empty marked string in case it fits the filter
// abc + b = a<mark>b</mark>c
function fuzzyMatchAndMark(str, filter) {
  var markedStr   = "";
  var filterLower = filter.toLowerCase();
  var strLower    = str.toLowerCase();
  var cur         = 0;

  for (var i = 0; i < filter.length; i++) {
    while (filterLower[i] !== strLower[cur] && cur < str.length) {
      markedStr += escapeHtmlText(str[cur++]);
    }
    if (cur === str.length) break;
    markedStr += "<mark>" + escapeHtmlText(str[cur++]) + "</mark>";
  }

  var matched = i === filter.length;

  if (matched && cur < str.length) markedStr += escapeHtmlText(str.substring(cur));
  return matched ? markedStr: null;
}

function CommandPalette(commandEnumerator, opts) {
  if (typeof commandEnumerator !== "function") throw Error("commandEnumerator must be a function");
  if (typeof opts !== "object") throw Error("opts must be an object");
  if (!opts.toggleKey || typeof opts.toggleKey !== "string" && !Array.isArray(opts.toggleKey)) {
    throw Error("toggleKey must be a string or an array of strings");
  }
  this.commands = commandEnumerator();
  if (!this.commands) return;
  // this.commands = [{
  //   action:      "sap_event_action_code_with_params"
  //   iconClass:   "icon icon_x ..."
  //   title:       "my command X"
  //   isAvailable: function, optional - re-checked whenever the list is filtered
  // }, ...];

  // one or more keys can open the palette, e.g. ["F1", "^p"]
  var toggleKeys  = Array.isArray(opts.toggleKey) ? opts.toggleKey : [opts.toggleKey];
  this.toggleKeys = toggleKeys.map(function(toggleKey) {
    if (typeof toggleKey !== "string") throw Error("Incorrect toggleKey");
    var isCtrl = toggleKey[0] === "^";
    var key    = isCtrl ? toggleKey.substring(1) : toggleKey;
    if (!key) throw Error("Incorrect toggleKey");
    return { key: key, ctrl: isCtrl };
  });

  this.hotkeyDescription = opts.hotkeyDescription;
  this.elements          = {
    palette: null,
    ul     : null,
    input  : null
  };
  this.selectIndex = -1; // not selected
  this.filter      = "";
  this.renderAndBindElements();
  this.hookEvents();
  Hotkeys.addHotkeyToHelpSheet(opts.toggleKey, opts.hotkeyDescription);

  CommandPalette.instances.push(this);
}

// Declared up front, not on first registration: the stage and repository
// overview pages ask isVisible() on every keypress, also when no palette got
// registered - e.g. one that had nothing to list (enumerateJumpAllFiles)
CommandPalette.instances = [];

CommandPalette.prototype.hookEvents = function() {
  gKeyboard.on("keydown", gKeyboard.order.palette, this.handleToggleKey.bind(this));
  closeOverlaysOnEscape();
  document.addEventListener("mousedown", this.handleOutsideClick.bind(this));
  this.elements.input.addEventListener("keydown", this.handleInputKeydown.bind(this));
  this.elements.input.addEventListener("keyup", this.handleInputKey.bind(this));
  this.elements.ul.addEventListener("click", this.handleUlClick.bind(this));
};

// Moving the selection on keydown lets a held arrow key repeat, and keeps the
// caret from jumping to the start or end of the input.
// Escape closes the palette on the Edge control and WebGUI (closeOverlaysOnEscape).
CommandPalette.prototype.handleInputKeydown = function(event) {
  var arrow = gKeyboard.getVerticalArrow(event);
  if (arrow === -1) {
    this.selectPrev();
  } else if (arrow === 1) {
    this.selectNext();
  } else {
    return;
  }
  event.preventDefault();
};

CommandPalette.prototype.handleOutsideClick = function(event) {
  var target = event.target || event.srcElement;
  if (this.elements.palette.style.display === "none" || this.elements.palette.contains(target)) return;
  this.toggleDisplay(false);
};

CommandPalette.prototype.renderCommandItem = function(cmd) {
  var li = document.createElement("li");
  if (cmd.iconClass) {
    var icon = document.createElement("i");

    icon.className = cmd.iconClass;
    li.appendChild(icon);
  }
  var titleSpan = document.createElement("span");
  li.appendChild(titleSpan);
  cmd.element   = li;
  cmd.titleSpan = titleSpan;
  return li;
};

CommandPalette.prototype.renderAndBindElements = function() {
  var div   = document.createElement("div");
  var input = document.createElement("input");
  var ul    = document.createElement("ul");

  div.className     = "cmd-palette";
  div.style.display = "none";
  input.placeholder = this.hotkeyDescription;
  for (var i = 0; i < this.commands.length; i++) ul.appendChild(this.renderCommandItem(this.commands[i]));
  div.appendChild(input);
  div.appendChild(ul);

  this.elements.palette = div;
  this.elements.input   = input;
  this.elements.ul      = ul;
  document.body.appendChild(div);
};

CommandPalette.prototype.handleToggleKey = function(event) {
  var isToggleKey = this.toggleKeys.some(function(toggleKey) {
    return event.key === toggleKey.key && (!toggleKey.ctrl || event.ctrlKey);
  });
  if (!isToggleKey) return;
  this.toggleDisplay();
  event.preventDefault();
};

CommandPalette.prototype.handleInputKey = function(event) {
  if (event.key === "Enter") {
    this.exec(this.getSelected());
  } else if (event.key === "Backspace" && !this.filter) {
    this.toggleDisplay(false);
  } else if (this.filter !== this.elements.input.value) {
    this.filter = this.elements.input.value;
    this.applyFilter();
    this.selectFirst();
  }
  event.preventDefault();
};

CommandPalette.prototype.applyFilter = function() {
  for (var i = 0; i < this.commands.length; i++) {
    var cmd = this.commands[i];
    if (cmd.isAvailable && !cmd.isAvailable()) {
      cmd.element.style.display = "none";
    } else if (!this.filter) {
      cmd.element.style.display = "";
      cmd.titleSpan.innerText   = cmd.title;
    } else {
      var matchedTitle = fuzzyMatchAndMark(cmd.title, this.filter);
      if (matchedTitle) {
        cmd.titleSpan.innerHTML   = matchedTitle;
        cmd.element.style.display = "";
      } else {
        cmd.element.style.display = "none";
      }
    }
  }
};

CommandPalette.prototype.applySelectIndex = function(newIndex) {
  if (newIndex !== this.selectIndex) {
    if (this.selectIndex >= 0) this.commands[this.selectIndex].element.classList.remove("selected");
    var newCmd = this.commands[newIndex];
    this.selectIndex = newIndex;
    if (newCmd) {
      newCmd.element.classList.add("selected");
      this.adjustScrollPosition(newCmd.element);
    }
  }
};

CommandPalette.prototype.selectFirst = function() {
  for (var i = 0; i < this.commands.length; i++) {
    if (this.commands[i].element.style.display === "none") continue; // skip hidden
    this.applySelectIndex(i);
    return;
  }
  this.applySelectIndex(-1);
};

CommandPalette.prototype.selectNext = function() {
  for (var i = this.selectIndex + 1; i < this.commands.length; i++) {
    if (this.commands[i].element.style.display === "none") continue; // skip hidden
    this.applySelectIndex(i);
    break;
  }
};

CommandPalette.prototype.selectPrev = function() {
  for (var i = this.selectIndex - 1; i >= 0; i--) {
    if (this.commands[i].element.style.display === "none") continue; // skip hidden
    this.applySelectIndex(i);
    break;
  }
};

CommandPalette.prototype.getSelected = function() {
  return this.commands[this.selectIndex];
};

CommandPalette.prototype.adjustScrollPosition = function(itemElement) {
  var bItem      = itemElement.getBoundingClientRect();
  var bContainer = this.elements.ul.getBoundingClientRect();

  bItem.top         = Math.round(bItem.top);
  bItem.bottom      = Math.round(bItem.bottom);
  bItem.height      = Math.round(bItem.height);
  bItem.mid         = Math.round(bItem.top + bItem.height / 2);
  bContainer.top    = Math.round(bContainer.top);
  bContainer.bottom = Math.round(bContainer.bottom);

  if (bItem.mid > bContainer.bottom - 2) {
    this.elements.ul.scrollTop += bItem.bottom - bContainer.bottom;
  } else if (bItem.mid < bContainer.top + 2) {
    this.elements.ul.scrollTop += bItem.top - bContainer.top;
  }
};

CommandPalette.prototype.toggleDisplay = function(forceState) {
  var isDisplayed   = (this.elements.palette.style.display !== "none");
  var tobeDisplayed = (forceState !== undefined) ? forceState : !isDisplayed;

  if (tobeDisplayed) {
    // auto close other command palettes
    CommandPalette.instances.forEach(function(instance) {
      instance.elements.palette.style.display = "none";
    });
  }

  this.elements.palette.style.display = tobeDisplayed ? "" : "none";
  if (tobeDisplayed) {
    this.commands.forEach(function(cmd) {
      if (cmd.getTitle) cmd.title = cmd.getTitle();
    });
    this.elements.input.value = "";
    this.filter = "";
    this.elements.input.focus();
    this.applyFilter();
    this.selectFirst();
  }
};

CommandPalette.prototype.getCommandByElement = function(element) {
  for (var i = 0; i < this.commands.length; i++) {
    if (this.commands[i].element === element) return this.commands[i];
  }
};

CommandPalette.prototype.handleUlClick = function(event) {
  var element = event.target || event.srcElement;
  if (!element) return;
  while (element && element !== this.elements.ul && element.nodeName !== "LI") {
    element = element.parentNode;
  }
  if (!element || element === this.elements.ul) return;
  this.exec(this.getCommandByElement(element));
};

CommandPalette.prototype.exec = function(cmd) {
  if (!cmd) return;
  this.toggleDisplay(false);
  if (typeof cmd.action === "function") {
    cmd.action();
  } else {
    submitSapeventForm(null, cmd.action);
  }
};

// Is any command palette visible?
CommandPalette.isVisible = function() {
  return (CommandPalette.instances || []).reduce(function(result, instance) { return result || instance.elements.palette.style.display !== "none" }, false);
};

function addHotkey(opts) {
  Hotkeys.addHotkeyToHelpSheet(opts.toggleKey, opts.hotkeyDescription);
}

/**********************************************************
 * Command Enumerators
 **********************************************************/

function createRepoCatalogEnumerator(catalog, action) {
  // expecting [{ key, isOffline, displayName }]
  return function() {
    return catalog.map(function(i) {
      return {
        action   : action + "?key=" + i.key,
        iconClass: i.isOffline ? "icon icon-plug darkgrey" : "icon icon-cloud-upload-alt blue",
        title    : i.displayName
      };
    });
  };
}

// The repository overview hides the actions that do not apply to the selected
// repository (e.g. Pull for an offline one) by leaving their list item without
// the "enabled" class, see RepoOverViewHelper.updateActionLinks. Every other
// anchor is always available.
function isActionLinkEnabled(anchor) {
  var listItem = anchor.parentElement;
  return !listItem || !listItem.classList.contains("action_link") || listItem.classList.contains("enabled");
}

function enumerateUiActions() {
  var items = [];
  function processUL(ulNode, prefix) {
    for (var i = 0; i < ulNode.children.length; i++) {
      var item = ulNode.children[i];
      if (item.nodeName !== "LI") continue; // unexpected node
      if (item.children.length >= 2 && item.children[1].nodeName === "UL") {
        // submenu detected
        var menutext = item.children[0].innerText;
        // special treatment for menus without text
        if (!menutext) {
          menutext = item.children[0].getAttribute("title");
        }
        processUL(item.children[1], menutext);
      } else if (item.firstElementChild && item.firstElementChild.nodeName === "A") {
        var anchor = item.firstElementChild;
        if (anchor.href && anchor.href !== "#") items.push([anchor, prefix]);
      }
    }
  }

  // toolbars and actionbars
  [].slice.call(document.querySelectorAll(".nav-container > ul[id*=toolbar], .nav-container > ul[id*=actionbar]"))
    .filter(function(toolbar) {
      return (toolbar && toolbar.nodeName === "UL");
    }).forEach(function(toolbar) {
      processUL(toolbar);
    });

  items = items.map(function(item) {
    var anchor = item[0];
    var prefix = item[1];
    // title is re-read on each palette open, some labels change dynamically
    // (e.g. commit/patch buttons on the stage page). Not from innerText: link
    // hints stay in the DOM once deployed, and for a link that is not rendered
    // - one in a closed dropdown - innerText includes their hidden codes.
    var getTitle = function() {
      return (prefix ? prefix + ": " : "") + getTextWithoutLinkHints(anchor).replace(/\s+/g, " ").trim();
    };
    return {
      // Clicking the wired anchor routes on every browser control (desktop and
      // WebGUI); no need to reconstruct the sapevent from the href, which ITS
      // rewrites on WebGUI anyway.
      action     : function() { clickSapEvent(anchor) },
      getTitle   : getTitle,
      title      : getTitle(),
      isAvailable: function() { return isActionLinkEnabled(anchor) }
    };
  });

  // forms
  [].slice.call(document.querySelectorAll("input[type='submit'], input[type='button'][data-sapevent]"))
    .forEach(function(input) {
      items.push({
        action: function() {
          // A direct form.submit() would bypass the picklist selection guard.
          if (input.type === "button" || input === document.querySelector(".picklist .main")) {
            clickSapEvent(input);
          } else if (input.form.action.includes(input.formAction) || input.classList.contains("main")) {
            submitForm(input.form);
          } else {
            submitSapeventForm({}, input.formAction, "post", input.form);
          }
        },
        title: (input.value === "Submit Query" ? input.title : input.value + " " + input.title.replace(/\[.*\]/, ""))
      });
    });

  // radio buttons
  [].slice.call(document.querySelectorAll("input[type='radio']"))
    .forEach(function(input) {
      items.push({
        isAvailable: function() { return isSelectableRadio(input) },
        action: function() {
          if (isSelectableRadio(input)) input.click();
        },
        title: document.querySelector("label[for='" + input.id + "']").textContent
      });
    });

  // others:
  // - links inside forms
  // - label links
  // - command links
  // - other header links
  [].slice.call(document.querySelectorAll("form a, a.command:not(.unlisted), #header ul:not([id*='toolbar']) a"))
    .filter(function(anchor) {
      return !!anchor.title || !!anchor.text;
    }).forEach(function(anchor) {
      items.push({
        action: function() {
          clickSapEvent(anchor);
        },
        title: (function() {
          var result = anchor.title + anchor.text;
          if (anchor.href.includes("label")) {
            result = "Label: " + result;
          }
          return result.trim();
        })()
      });
    });

  return items;
}

function enumerateJumpAllFiles() {
  var root = document.getElementById("jump");
  if (!root || root.nodeName !== "UL") return null;

  return Array
    .prototype.slice.call(root.children)
    .filter(function(elem) { return elem.nodeName === "LI" })
    .map(function(listItem) {
      var title = listItem.children[0].childNodes[0].textContent;
      return {
        action: root.onclick.bind(null, title),
        title : title
      };
    });
}

/**********************************************************
 * Save Scroll Position
 **********************************************************/

// Not supported by Java GUI, and the quota can be exhausted anywhere:
// remembering the scroll offset must never abort the action it wraps.
function saveScrollPosition() {
  writeStoredState("sessionStorage", "scrollTop", document.querySelector("html").scrollTop);
}

function restoreScrollPosition() {
  var scrollTop = readStoredValue("sessionStorage", "scrollTop");
  if (scrollTop) {
    document.querySelector("html").scrollTop = scrollTop;
  }
  writeStoredState("sessionStorage", "scrollTop", 0);
}

function memorizeScrollPosition(fn) {
  return function() {
    saveScrollPosition();
    return fn.apply(this, arguments);
  };
}

// Keep list pages independent of the one-shot scroll position used by diffs.
function rememberScrollPosition(pageId) {
  var storage;
  var key = "scrollTop:" + pageId;
  try {
    storage = window.sessionStorage;
    if (!storage) return;
    // Storage can be present but inaccessible in embedded browser controls.
    storage.getItem(key);
  } catch (err) { return err }

  function save() {
    var root = document.scrollingElement || document.documentElement;
    try {
      storage.setItem(key, window.pageYOffset || root.scrollTop);
    } catch (err) { return err }
  }

  function restore() {
    try {
      var position = Number(storage.getItem(key));
      if (isFinite(position) && position >= 0) window.scrollTo(0, position);
    } catch (err) { return err }
    window.addEventListener("scroll", save);
    // Capture the final position before links, hotkeys or forms navigate away.
    document.addEventListener("click", save, true);
    document.addEventListener("submit", save, true);
  }

  // Wait for layout and the overview's saved display settings to be restored.
  if (document.readyState === "complete") {
    restore();
  } else {
    window.addEventListener("load", restore);
  }
}

/**********************************************************
 * Sticky Header
 **********************************************************/

/* https://www.w3schools.com/howto/howto_js_navbar_sticky.asp */
/* Note: We have to use JS since IE does not support CSS position:sticky */

// When the user scrolls the page, execute toggleSticky
window.onscroll = function() { toggleSticky() };

// Add the sticky class to the navbar when you reach its scroll position.
// Remove "sticky" when you leave the scroll position
function toggleSticky() {
  var body   = document.getElementsByTagName("body")[0];
  var header = document.getElementById("header");
  var sticky = header.offsetTop;

  var stickyClass = "sticky";
  if (body.classList.contains("full_width")) {
    stickyClass = "sticky_full_width";
  }

  if (window.pageYOffset >= sticky) {
    header.classList.add(stickyClass);
  } else {
    header.classList.remove(stickyClass);
  }
}

/**********************************************************
 * Browser Control
 **********************************************************/

// Local links must not create history entries: their popstate would be
// mistaken for browser Back. Run after the link's own click handler so that
// dummy links can still toggle controls or submit forms normally.
function handleLocalFragmentClick(event) {
  if (event.defaultPrevented) return;
  var anchor = event.target || event.srcElement;
  while (anchor && anchor.nodeName !== "A") anchor = anchor.parentNode;
  if (!anchor) return;

  var href = anchor.getAttribute("href");
  if (!href || href.charAt(0) !== "#") return;

  // ITS rewrites SAP-event links to #sapeventNN. These must retain their
  // routing behavior. A literal "#" is still a dummy, including form links
  // whose data-sapevent is consumed by an onclick submit handler.
  if (href !== "#" && (anchor.getAttribute("data-sapevent")
    || /sapevent/i.test(anchor.hrefsav || "") || /^#sapevent\d+$/i.test(href))) return;

  // Explicit new-window/download links are not in-page navigation.
  var target = anchor.getAttribute("target");
  if (target && target.toLowerCase() !== "_self" || anchor.hasAttribute("download")) return;

  event.preventDefault();
  if (href === "#") return;

  var id = href.substring(1);
  try { id = decodeURIComponent(id) }
  catch (error) { /* A literal percent can also occur in an element ID. */ } // eslint-disable-line no-unused-vars
  var destination = document.getElementById(id) || document.getElementsByName(id)[0];
  if (destination) destination.scrollIntoView();
}

document.addEventListener("click", handleLocalFragmentClick);

// Toggle display of warning message when using Edge (based on Chromium) browser control
// Todo: Remove once https://github.com/abapGit/abapGit/issues/4841 is fixed
function toggleBrowserControlWarning() {
  // The warning is about the Edge control, so hide it wherever that is not what
  // we run in: on the old IE control, and on a GUI that embeds no browser
  // control at all (see gEnv.browserControl)
  if (gEnv.browserControl !== "Edge") {
    var elBrowserControlWarning = document.getElementById("browser-control-warning");
    if (elBrowserControlWarning) {
      elBrowserControlWarning.style.display = "none";
    }
  }
}

// Output type of HTML control in the abapGit footer
function displayBrowserControlFooter() {
  // Only report a control where there is one (see gEnv.browserControl). Reading
  // the user agent on the HTML GUI once reported "IE" for a user on Chrome.
  var out = document.getElementById("browser-control-footer");
  if (!out || !gEnv.browserControl) return;
  out.innerHTML = " - " + gEnv.browserControl;
}

// Redirect browser "Back" navigation to the SAPGUI back sapevent (action "go_back").
//
// Browser/back-button navigation is not directly cancelable, so we use the
// History API sentinel trick: push a dummy history entry, then on each popstate
// (Back press) re-push it (so we never actually leave the page) and fire the
// SAPGUI back sapevent instead. The old IE-based control lacks reliable
// pushState support, so it becomes a no-op there.
//
// popstate does not only fire on user Back presses: the browser control emits
// it while handling a sapevent navigation too (it cancels/re-renders the
// navigation, which traverses our injected sentinel entry). Those self-initiated
// navigations set gSapeventNavPending (in submitSapeventForm, and in
// triggerSapEventBack before the Back-element click), so we can skip them and
// only trigger go_back for a genuine Back press.
function redirectBrowserBackToSapEvent(backAction) {
  backAction = backAction || "go_back";
  goBackOnEscape(backAction);
  if (!window.history || !window.history.pushState) return;

  // Arm the trap: this sentinel entry absorbs the first Back press
  window.history.pushState({ abapGitBackTrap: true }, "");

  // The browser SAP GUI for Java embeds has no key for Back (nor an entry in
  // its context menu), so Alt+Left is taken here. Everywhere else the browser
  // goes back itself and the popstate below handles it; a second go_back would
  // follow if it were taken there too. Also in input fields, as browsers do.
  if (!gEnv.isWebGui && !gEnv.isSapGuiForWindows) {
    gKeyboard.on("keydown", gKeyboard.order.browserBack, function(event) {
      if (event.defaultPrevented || !event.altKey || event.ctrlKey || event.shiftKey || event.metaKey) return;
      if (event.key !== "ArrowLeft" && event.keyCode !== 37) return;
      event.preventDefault();
      triggerSapEventBack(backAction);
    });
  }

  window.addEventListener("popstate", function() {
    // Re-arm so subsequent Back presses are also captured
    window.history.pushState({ abapGitBackTrap: true }, "");

    // Ignore popstate caused by our own sapevent navigation (consume the flag)
    if (gSapeventNavPending) {
      gSapeventNavPending = false;
      return;
    }

    triggerSapEventBack(backAction);
  });

  // A sapevent that leaves the page in place (no_more_act, e.g. stage_filter or
  // clipboard) is not followed by a popstate on WebGUI, so the flag would stay
  // set and swallow the next genuine Back press. A genuine Back press always
  // starts with user input, while the control emits its popstate right after
  // the submit - so the next input ends the wait. Not keyup: Enter submits on
  // keypress, and its keyup can come before the control's popstate.
  // On the document, not the window: the WebGUI busy lock stops input during a
  // round trip on the window, so that input never gets here.
  ["keydown", "mousedown", "contextmenu"].forEach(function(name) {
    document.addEventListener(name, function() { gSapeventNavPending = false }, true);
  });
}

// Find the server-rendered elements (anchors / submit inputs) the backend
// rendered for a given sapevent action. Used to trigger the action by clicking
// one, which routes on every browser control - on WebGUI ITS rewrites the href
// and drives the submit through its own machinery, so we cannot rebuild the
// navigation ourselves - and to annotate hotkey tooltips.
//
// Matches the backend's data-sapevent marker first: it carries the original
// action and survives ITS href rewriting on WebGUI. Falls back to
// hrefsav/href/formaction on the desktop controls. Whole-word match so
// "go_back" does not also match "go_back_something".
function findSapEventElements(action) {
  if (!action || /^#+$/.test(action)) return [];

  // Escape regex metacharacters so actions like "jump?key=1" cannot break the
  // pattern (\b still assumes word-shaped action names, which all current are)
  var re = new RegExp("\\b" + action.replace(/[.*+?^${}()|[\]\\]/g, "\\$&") + "\\b");
  return [].slice
    .call(document.querySelectorAll("a, input[type='submit'], input[type='button'][data-sapevent]"))
    .filter(function(el) {
      var target = el.getAttribute("data-sapevent");
      if (!target) {
        // getAttribute, not the formAction property: the property falls back to
        // the document URL when the attribute is absent, and a WebGUI document
        // URL can carry both "OnSAPEvent" and "PARAMS=<action>" and so match
        // every submit button on the page.
        target = el.hrefsav || el.href || el.getAttribute("formaction") || "";
        if (!/sapevent/i.test(target)) return false;
      }
      return re.test(target);
    });
}

// First matching sapevent element (anchor preferred), or undefined. Shared by
// the browser-back trap (triggerSapEventBack) and the hotkey handler.
//
// When a page renders the same action more than once (typically a toolbar entry
// plus an inline link) we deliberately take the first one in document order,
// i.e. the toolbar entry. All renderings of an action point at the same target,
// so the choice only decides which element receives the synthetic click.
function findSapEventElement(action) {
  var elements = findSapEventElements(action);
  var anchors  = elements.filter(function(el) { return el.nodeName === "A" });
  return (anchors.length ? anchors : elements)[0];
}

function triggerSapEventBack(backAction) {
  gSapeventNavPending = true; // self-initiated; ignore the popstate this causes

  // If the page renders a Back element, click it so the control's own handler
  // runs - as if the user clicked Back in the UI (works on WebGUI and desktop).
  var elBack = findSapEventElement(backAction);
  if (elBack) {
    elBack.click();
    return;
  }

  // No Back element on this page (e.g. repo list) -> submit go_back directly,
  // so browser Back mirrors F3 everywhere (e.g. leaving a top-level page).
  // This reuses the page-global sapevent form, so it routes on WebGUI as well
  // as on the desktop browser controls.
  submitSapeventForm({}, backAction);
}

// Escape goes back, as in SAP GUI for Java. There SAP GUI sends Escape as a
// graceful go_back itself: an in-page popup treats it as cancel, any other page
// goes back, and the start page leaves abapGit. Taking the key here too would go
// back twice. On the Edge control and on WebGUI Escape did nothing, so the page
// sends that go_back itself. Not on the IE control, where this was never tried.
//
// Also while typing in a field, as in Java. Not while something the page opened
// itself is open: that must not take the page with it. The source viewer stops
// every key while it is open, before these handlers see it.
//
// keypress and keyup are cancelled as well: on the Edge control, an Escape keyup
// that reaches SAP GUI leaves abapGit.
function goBackOnEscape(backAction) {
  if (!gEnv.isWebGui && gEnv.browserControl !== "Edge") return;

  function isPageOverlayOpen() {
    var hotkeys = document.getElementById("hotkeys");
    return CommandPalette.isVisible()
      || LinkHints.areHintsDisplayed
      || Boolean(hotkeys && hotkeys.style.display !== "none")
      || Boolean(document.querySelector(".force-nav-hover"));
  }

  function onEscape(event) {
    var isEscape = event.key === "Escape" || event.key === "Esc" || (event.keyCode || event.which) === 27;
    if (!isEscape || isPageOverlayOpen()) return;
    event.preventDefault();
    // A held key repeats keydown, the round trip must start once. Not a flag
    // per page: when the user answers "No" to leaving a form with unsaved
    // changes, WebGUI keeps this very page, and the next press must work.
    if (event.type !== "keydown" || event.repeat) return;
    triggerSapEventBack(backAction);
  }

  ["keydown", "keypress", "keyup"].forEach(function(type) {
    gKeyboard.on(type, gKeyboard.order.browserBack, onEscape);
  });
}

/**********************************************************
 * Popup Control
 **********************************************************/

// Keeps Tab and Shift+Tab inside the in-page popup (zcl_abapgit_gui_in_page_modal)
// while it is open. On the document, not the popup: right after rendering the
// focus is still on the page behind it, where a listener of the popup never
// hears the key.
// eslint-disable-next-line no-unused-vars
function trapFocus() {
  var modal = document.getElementById("modal");
  if (!modal) return;

  // Read on every key, the popup can change. Hidden controls (e.g. the radio
  // buttons behind the labels of a picklist) and tabindex="-1" (the hidden
  // submit button) are no tab stops.
  function getTabStops() {
    var candidates = modal.querySelectorAll("button, [href], input, select, textarea, [tabindex]");
    var tabStops = [];
    for (var i = 0; i < candidates.length; i++) {
      var candidate = candidates[i];
      if (candidate.disabled || candidate.getAttribute("tabindex") === "-1") continue;
      if (!candidate.offsetWidth && !candidate.offsetHeight && !candidate.getClientRects().length) continue;
      tabStops.push(candidate);
    }
    return tabStops;
  }

  // No initial focus on the main button: while a button has focus, link hints
  // and letter hotkeys are off (gKeyboard.isTyping), and letting them
  // through would make Enter fire both the button and its Enter hotkey.

  document.addEventListener("keydown", function(event) {
    if ((event.keyCode || event.which) !== 9 || event.ctrlKey || event.altKey || event.metaKey) return;

    var tabStops = getTabStops();
    if (tabStops.length === 0) return;

    var current = tabStops.indexOf(document.activeElement);
    var target;
    if (current === -1) {
      target = event.shiftKey ? tabStops[tabStops.length - 1] : tabStops[0];
    } else if (event.shiftKey && current === 0) {
      target = tabStops[tabStops.length - 1];
    } else if (!event.shiftKey && current === tabStops.length - 1) {
      target = tabStops[0];
    }
    if (!target) return; // inside the popup, the browser moves on itself

    event.preventDefault();
    target.focus();
  }, true);
}

/**********************************************************
 * Source Viewer
 **********************************************************/

function SourceViewer() {
  this.sources = [
    { title: "HTML source (1)", getContent: this.getHtmlSource },
    { title: "css/common.css (2)", url: "css/common.css" },
    { title: "css/bundle.css (3)", url: "css/bundle.css" },
    { title: "css/ag-icons.css (4)", url: "css/ag-icons.css" },
    { title: "js/common.js (5)", url: "js/common.js" }
  ];
  this.overlay = null;
  this.source = null;
  this.lineNumbers = null;
  this.activeSource = null;
  this.validationUnlock = null;
}

SourceViewer.prototype.getHtmlSource = function() {
  var doctype = document.doctype ? "<!DOCTYPE " + document.doctype.name + ">\n" : "";
  return doctype + document.documentElement.outerHTML;
};

SourceViewer.prototype.getStylesheetSource = function(url) {
  var styleSheets = document.styleSheets;
  var index;
  var ruleIndex;
  var rules;
  var source = "";

  for (index = 0; index < styleSheets.length; index++) {
    if (!styleSheets[index].href || styleSheets[index].href.indexOf(url) === -1) continue;

    try {
      rules = styleSheets[index].cssRules || styleSheets[index].rules;
    } catch (error) { // eslint-disable-line no-unused-vars
      this.reportError("Could not access " + url + " from the document stylesheets.");
      return "";
    }

    for (ruleIndex = 0; ruleIndex < rules.length; ruleIndex++) {
      source += rules[ruleIndex].cssText + "\n";
    }
    return source;
  }

  this.reportError("Could not find " + url + " in the document stylesheets.");
  return "";
};

SourceViewer.prototype.log = function(message) {
  if (window.console && window.console.log) {
    window.console.log("abapGit source viewer: " + message);
  }
};

SourceViewer.prototype.reportError = function(message) {
  this.log(message);
  window.alert("abapGit source viewer error:\n" + message);
};

SourceViewer.prototype.updateLineNumbers = function(content) {
  var lineCount = content ? content.split(/\r\n|\r|\n/).length : 1;
  var lineNumbers = [];
  var index;

  for (index = 1; index <= lineCount; index++) {
    lineNumbers.push(index);
  }
  this.lineNumbers.textContent = lineNumbers.join("\n");
  this.lineNumbers.scrollTop = 0;
};

SourceViewer.prototype.getAssetSource = function(url, success) {
  var request = new XMLHttpRequest();
  var sourceViewer = this;
  var isHandled = false;

  request.onreadystatechange = function() {
    if (request.readyState !== 4) return;

    isHandled = true;
    if ((request.status >= 200 && request.status < 300) ||
        (request.status === 0 && request.responseText)) {
      sourceViewer.log("loaded " + url + " (" + request.responseText.length + " bytes)");
      success(request.responseText);
    } else {
      sourceViewer.reportError("Could not load " + url + " (HTTP status " + request.status + ").");
    }
  };

  request.onerror = function() {
    if (!isHandled) {
      isHandled = true;
      sourceViewer.reportError("Network error while loading " + url + ".");
    }
  };

  try {
    sourceViewer.log("loading " + url + " with XMLHttpRequest");
    request.open("GET", url, true);
    request.send();
  } catch (error) {
    sourceViewer.reportError("Could not request " + url + ": " + error.message);
  }
};

SourceViewer.prototype.lockValidation = function() {
  var busy = document.createElement("div");
  var previousFocus = document.activeElement;
  var sourceViewer = this;
  var inputEvents = ["click", "dblclick", "mousedown", "mouseup", "pointerdown", "pointerup",
    "touchstart", "touchend", "keydown", "keypress", "keyup", "submit", "contextmenu"];

  busy.className = "source-viewer-busy";
  busy.tabIndex = -1;
  busy.setAttribute("role", "status");
  busy.setAttribute("aria-busy", "true");
  busy.textContent = "Validating HTML...";
  busy.style.cssText = "position:fixed;top:0;left:0;width:100%;height:100%;" +
    "z-index:2147483647;cursor:wait;background:rgba(0,0,0,0.5);color:#fff;" +
    "display:flex;align-items:center;justify-content:center;font:16px sans-serif;";

  function blockInput(event) {
    event.preventDefault();
    event.stopImmediatePropagation();
  }

  this.validationUnlock = function() {
    inputEvents.forEach(function(name) { window.removeEventListener(name, blockInput, true) });
    window.removeEventListener("pageshow", sourceViewer.validationUnlock);
    if (busy.parentNode) busy.parentNode.removeChild(busy);
    sourceViewer.validationUnlock = null;
    if (previousFocus && document.body.contains(previousFocus)) previousFocus.focus();
  };
  inputEvents.forEach(function(name) { window.addEventListener(name, blockInput, true) });
  window.addEventListener("pageshow", this.validationUnlock);
  document.body.appendChild(busy);
  busy.focus();
};

SourceViewer.prototype.validateHtml = function() {
  if (this.validationUnlock) return;
  var form = document.createElement("form");
  var fields = {
    fragment: this.activeSource === this.sources[0] ? this.source.value : this.sources[0].content,
    prefill: "0",
    doctype: "Inline",
    group: "1",
    ss: "1",
    outline: "1"
  };

  form.method = "post";
  form.action = "https://validator.w3.org/check";
  form.enctype = "multipart/form-data";
  form.acceptCharset = "UTF-8";
  // Desktop SAP GUI opens _blank externally with only the URL, losing POST data.
  form.target = gEnv.isWebGui ? "_blank" : "_self";
  form.style.display = "none";
  Object.keys(fields).forEach(function(name) {
    var input = document.createElement("input");
    input.type = "hidden";
    input.name = name;
    input.value = fields[name];
    form.appendChild(input);
  });
  document.body.appendChild(form);
  try {
    if (!gEnv.isWebGui) this.lockValidation();
    form.submit();
  } catch (error) {
    if (this.validationUnlock) this.validationUnlock();
    this.reportError("Could not submit HTML to the W3C validator: " + error.message);
  } finally {
    document.body.removeChild(form);
  }
};

SourceViewer.prototype.show = function() {
  var overlay = document.createElement("div");
  var heading = document.createElement("div");
  var close = document.createElement("button");
  var tabs = document.createElement("div");
  var validate = document.createElement("button");
  var sourceContainer = document.createElement("div");
  var lineNumbers = document.createElement("pre");
  var source = document.createElement("textarea");
  var sourceViewer = this;

  this.sources[0].content = this.getHtmlSource();
  overlay.className = "source-viewer";
  overlay.tabIndex = -1;
  heading.className = "source-viewer-heading";
  heading.appendChild(document.createTextNode("Source Viewer (X to close)"));
  close.type = "button";
  close.innerHTML = "&times;";
  close.className = "source-viewer-close";
  close.title = "Close (X)";
  tabs.className = "source-viewer-tabs";
  sourceContainer.className = "source-viewer-content";
  lineNumbers.setAttribute("aria-hidden", "true");
  lineNumbers.className = "source-viewer-line-numbers";
  source.wrap = "soft";
  source.className = "source-viewer-source";

  overlay.appendChild(heading);
  heading.appendChild(close);
  overlay.appendChild(tabs);
  sourceContainer.appendChild(lineNumbers);
  sourceContainer.appendChild(source);
  overlay.appendChild(sourceContainer);
  document.body.appendChild(overlay);
  this.overlay = overlay;
  this.source = source;
  this.lineNumbers = lineNumbers;

  source.onscroll = function() {
    lineNumbers.scrollTop = source.scrollTop;
  };

  this.sources.forEach(function(sourceDefinition) {
    var tab = document.createElement("button");
    tab.type = "button";
    tab.appendChild(document.createTextNode(sourceDefinition.title));
    tab.className = "source-viewer-tab";
    tab.onclick = function() {
      sourceViewer.selectSource(sourceDefinition);
    };
    sourceDefinition.tab = tab;
    tabs.appendChild(tab);
  });

  validate.type = "button";
  validate.className = "source-viewer-tab";
  validate.appendChild(document.createTextNode("Validate HTML"));
  validate.title = "Send HTML source to the W3C validator" +
    (gEnv.isWebGui ? " (opens in a new tab)" : " (opens in the SAP GUI browser control)");
  validate.onclick = function() {
    sourceViewer.validateHtml();
  };
  tabs.appendChild(validate);

  function stopEvent(event) {
    event.preventDefault();
    event.stopPropagation();
    if (event.stopImmediatePropagation) event.stopImmediatePropagation();
    event.returnValue = false;
    event.cancelBubble = true;
  }

  function removeKeyboardHandler() {
    document.removeEventListener("keydown", handleViewerKey, true);
    document.removeEventListener("keypress", handleViewerKey, true);
    document.removeEventListener("keyup", handleViewerKey, true);
  }

  function closeViewer(event) {
    if (event) stopEvent(event);
    if (overlay.parentNode) overlay.parentNode.removeChild(overlay);
    sourceViewer.overlay = null;
    sourceViewer.source = null;
    sourceViewer.lineNumbers = null;
    sourceViewer.activeSource = null;
  }

  // Not Escape: SAP GUI acts on that key whatever the page does with it.
  // SAP GUI for Java leaves abapGit, and the Edge control loses the keyboard focus.
  function isCloseKey(event) {
    return event.key === "x" || event.key === "X" || event.keyCode === 88;
  }

  function getTabIndex(event) {
    if (event.key >= "1" && event.key <= "5") return Number(event.key) - 1;
    if (event.keyCode >= 49 && event.keyCode <= 53) return event.keyCode - 49;
    return -1;
  }

  function handleViewerKey(event) {
    var tabIndex;

    if (event.ctrlKey || event.altKey || event.shiftKey || event.metaKey) return;

    if (isCloseKey(event)) {
      stopEvent(event);
      if (event.type === "keydown") closeViewer();
      if (event.type === "keyup") removeKeyboardHandler();
      return;
    }

    tabIndex = getTabIndex(event);
    if (tabIndex < 0 || tabIndex >= sourceViewer.sources.length) return;

    stopEvent(event);
    if (event.type === "keydown") sourceViewer.selectSource(sourceViewer.sources[tabIndex]);
  }

  close.onclick = function(event) {
    closeViewer(event);
    removeKeyboardHandler();
  };
  document.addEventListener("keydown", handleViewerKey, true);
  document.addEventListener("keypress", handleViewerKey, true);
  document.addEventListener("keyup", handleViewerKey, true);

  this.selectSource(this.sources[0]);
  return overlay;
};

SourceViewer.prototype.selectSource = function(sourceDefinition) {
  var sourceViewer = this;

  this.activeSource = sourceDefinition;
  this.sources.forEach(function(item) {
    item.tab.className = "source-viewer-tab" +
      (item === sourceDefinition ? " source-viewer-tab-active" : "");
  });
  this.source.value = "Loading...";
  this.updateLineNumbers(this.source.value);

  function display(content) {
    if (sourceViewer.activeSource !== sourceDefinition || !sourceViewer.source) return;
    sourceViewer.source.value = content;
    sourceViewer.updateLineNumbers(content);
    sourceViewer.source.focus();
    sourceViewer.source.setSelectionRange(0, 0);
    sourceViewer.source.scrollTop = 0;
    sourceViewer.source.scrollLeft = 0;
  }

  if (sourceDefinition.content !== undefined) {
    display(sourceDefinition.content);
  } else if (sourceDefinition.getContent) {
    sourceDefinition.content = sourceDefinition.getContent(sourceDefinition.url);
    display(sourceDefinition.content);
  } else if (gEnv.isInternetExplorer && sourceDefinition.url.indexOf("css/") === 0) {
    sourceDefinition.content = this.getStylesheetSource(sourceDefinition.url);
    display(sourceDefinition.content);
  } else if (gEnv.isInternetExplorer) {
    display("Internet Explorer cannot display cached JavaScript source.\n" +
      "Use the Edge WebView2 browser control for this source view.");
  } else {
    this.getAssetSource(sourceDefinition.url, function(content) {
      sourceDefinition.content = content;
      display(content);
    });
  }
};

SourceViewer.prototype.handleKeydown = function(event) {
  if (!event.ctrlKey || !event.shiftKey || event.altKey ||
      (event.key !== "?" && event.keyCode !== 191)) return;

  event.preventDefault();
  event.stopPropagation();
  if (event.stopImmediatePropagation) event.stopImmediatePropagation();
  this.log("shortcut Ctrl+Shift+? requested source viewer");
  if (!this.overlay) this.show();
};

function registerSourceViewerShortcuts() {
  var sourceViewer = new SourceViewer();
  gKeyboard.on("keydown", gKeyboard.order.sourceViewer, sourceViewer.handleKeydown.bind(sourceViewer));
}

registerSourceViewerShortcuts();
