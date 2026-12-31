const assert = require("node:assert/strict");
const test = require("node:test");
const loadUi = require("./load-ui.cjs");

function field(attrs = {}) {
  return {
    attrs: { ...attrs },
    value: attrs.value,
    setAttribute(name, value) {
      this.attrs[name] = String(value);
      if (name === "value") this.value = String(value);
    }
  };
}

// Only the form/field operations used by submitSapeventForm are modeled here.
function page({ action = "SAPEVENT:old", fields = [], webgui = false, global = true, prefix = "" } = {}) {
  const submissions = [];
  const form = {
    id: "global_sapevent_form",
    attrs: { action },
    elements: fields,
    getAttribute(name) { return this.attrs[name] ?? null; },
    setAttribute(name, value) { this.attrs[name] = value; },
    querySelectorAll(selector) {
      if (selector === "input[name='PARAMS']") return this.elements.filter(f => f.attrs.name === "PARAMS");
      assert.equal(selector, "input[data-sapevent-field]");
      return this.elements.filter(f => "data-sapevent-field" in f.attrs);
    },
    appendChild(input) { input.parentNode = this; this.elements.push(input); },
    removeChild(input) { this.elements.splice(this.elements.indexOf(input), 1); },
    submit() {
      // Every submit has to arm the browser-back guard, not just the first one:
      // consume the flag so a later submit that forgot to set it is caught too.
      assert.equal(context.gSapeventNavPending, true);
      context.gSapeventNavPending = false;
      submissions.push({
        action: this.attrs.action,
        method: this.attrs.method,
        fields: this.elements.map(f => ({ name: f.attrs.name, value: f.value }))
      });
    }
  };
  fields.forEach(f => { f.parentNode = form; });
  const context = loadUi({ document: {
    addEventListener() {},
    getElementById(id) { return global && id === form.id ? form : null; },
    querySelector() { return null; },
    createElement(tag) {
      assert.equal(tag, "input");
      return field();
    },
    body: { appendChild(node) { assert.equal(node, form); } }
  } });
  context.setEnvironment({ isWebGui: webgui, sapeventPrefix: prefix });
  return { context, form, submissions };
}

for (const prefix of ["", "file:///", "sap-cust://sap-place-holder/"]) {
  test(`desktop submission uses the configured prefix ${JSON.stringify(prefix)}`, () => {
    const { context, submissions } = page({ prefix });
    context.submitSapeventForm({ message: "a & b" }, "save");
    assert.deepEqual(submissions, [{
      action: prefix + "SAPEVENT:save", method: "post",
      fields: [{ name: "message", value: "a & b" }]
    }]);
  });
}

test("an explicit desktop sapevent URL is preserved", () => {
  const { context, submissions } = page({ prefix: "file:///" });
  context.submitSapeventForm({}, "sap-cust://sap-place-holder/SAPEVENT:save?key=1");
  assert.equal(submissions[0].action, "sap-cust://sap-place-holder/SAPEVENT:save?key=1");
});

test("WebGUI updates every PARAMS field and preserves ITS routing fields and action", () => {
  const fields = [field({ name: "PARAMS", value: "old" }), field({ name: "PARAMS", value: "other" }),
    field({ name: "~control", value: "116" }), field({ name: "~event", value: "OnSAPEvent" })];
  const { context, submissions } = page({ webgui: true, action: "https://host/webgui", fields });
  context.submitSapeventForm({ message: "keep me" }, "save?key=a&other=b");
  assert.deepEqual(submissions[0], {
    action: "https://host/webgui", method: "post",
    fields: [
      { name: "PARAMS", value: "save?key=a&other=b" },
      { name: "PARAMS", value: "save?key=a&other=b" },
      { name: "~control", value: "116" }, { name: "~event", value: "OnSAPEvent" },
      { name: "message", value: "keep me" }
    ]
  });
});

test("WebGUI action routing encodes the event without changing the routing prefix", () => {
  const routing = "https://host/webgui?~control=116&~event=OnSAPEvent&ALINK=1&frameName=&PARAMS=";
  const { context, submissions } = page({ webgui: true, action: routing + "old" });
  context.submitSapeventForm({}, "save?key=100%&value=a+b#c");
  assert.equal(submissions[0].action, routing + "save?key=100%25%26value=a%2Bb%23c");
});

for (const action of ["search", "search?repo=1"]) {
  test(`GET parameters survive WebGUI POST conversion for ${action}`, () => {
    const { context, submissions } = page({ webgui: true, fields: [field({ name: "PARAMS", value: "old" })] });
    context.submitSapeventForm({ "search term": "a &+#%ä" }, action, "GET");
    assert.deepEqual(submissions[0].fields, [{
      name: "PARAMS", value: action + (action.includes("?") ? "&" : "?") + "search%20term=a%20%26%2B%23%25%C3%A4"
    }]);
    assert.equal(submissions[0].method, "post");
  });
}

test("reusing the global form removes only previously generated fields", () => {
  const { context, submissions } = page({ webgui: true, fields: [
    field({ name: "PARAMS", value: "old" }), field({ name: "token", value: "keep" })
  ] });
  context.submitSapeventForm({ filterValue: "first" }, "stage_filter");
  context.submitSapeventForm({ filterValue: "second" }, "stage_filter");
  context.submitSapeventForm({}, "go_back");
  assert.deepEqual(submissions.map(s => s.fields), [
    [{ name: "PARAMS", value: "stage_filter" }, { name: "token", value: "keep" }, { name: "filterValue", value: "first" }],
    [{ name: "PARAMS", value: "stage_filter" }, { name: "token", value: "keep" }, { name: "filterValue", value: "second" }],
    [{ name: "PARAMS", value: "go_back" }, { name: "token", value: "keep" }]
  ]);
});

test("an explicitly supplied ITS form keeps user fields and normalizes valueless elements", () => {
  const { context, form, submissions } = page({ webgui: true, global: false, fields: [
    field({ name: "PARAMS", value: "old" }), field({ name: "message", value: "keep me" }), field()
  ] });
  context.submitSapeventForm({}, "save", "post", form);
  assert.deepEqual(submissions[0].fields, [
    { name: "PARAMS", value: "save" }, { name: "message", value: "keep me" }, { name: undefined, value: "" }
  ]);
});

// The entries the browser sends after the formdata listeners of the page ran
function sentFormData(env, entries, action = "sapevent:go") {
  const listeners = [];
  const context = loadUi({ navigator: { userAgent: "Edg" }, document: {
    addEventListener(type, listener) { if (type === "formdata") listeners.push(listener); },
    querySelector() { return null; }
  } });
  context.setEnvironment(env);
  const formData = new FormData();
  entries.forEach(([name, value]) => formData.append(name, value));
  const target = { getAttribute: name => name === "action" ? action : null };
  listeners.forEach(listener => listener({ formData, target }));
  return Array.from(formData.entries());
}

for (const isSapGuiForWindows of [false, true]) {
  test(`form values keep "&" and "%", SAP GUI for Windows: ${isSapGuiForWindows}`, () => {
    assert.deepEqual(sentFormData({ isWebGui: false, isSapGuiForWindows }, [
      ["comment", "A & B + 100% %26"],
      ["same", "1"],
      ["path&x", "ok"],
      ["same", "2&3"]
    ]), [
      ["comment", "A %26 B + 100%25 %2526"],
      ["same", "1"],
      ["path%26x", "ok"],
      ["same", "2%263"]
    ]);
  });
}

test("SAP GUI for HTML gets the form values as they are", () => {
  const entries = [["comment", "A & B 100%"]];
  assert.deepEqual(sentFormData({ isWebGui: true, isSapGuiForWindows: false }, entries), entries);
});

test("a file in a form stays a file", () => {
  const [[name, file]] = sentFormData({ isWebGui: false }, [["file", new File(["x"], "a&b.txt")]]);
  assert.equal(name, "file");
  assert.equal(file.name, "a&b.txt");
});

test("a form for a web site is sent as it is", () => {
  const entries = [["fragment", "<a href=\"?x=1&y=2\">100%</a>"]];
  assert.deepEqual(sentFormData({ isWebGui: false }, entries, "https://validator.w3.org/nu/"), entries);
});

test("form data without special characters is not rebuilt", () => {
  const listeners = [];
  const context = loadUi({ document: {
    addEventListener(type, listener) { if (type === "formdata") listeners.push(listener); },
    querySelector() { return null; }
  } });
  context.setEnvironment({ isWebGui: false });
  const formData = new FormData();
  formData.append("/src/zfoo.prog.abap", "A");
  formData.delete = formData.append = () => assert.fail("rebuilt");
  assert.equal(listeners.length, 1);
  listeners[0]({ formData, target: { getAttribute: () => "sapevent:stage_commit" } });
});
