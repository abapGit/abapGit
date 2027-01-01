const assert = require("node:assert/strict");
const test = require("node:test");
const loadUi = require("./load-ui.cjs");

function page(file = "file.abap") {
  const lines = ["patch_line_file.abap_1_1", "patch_line_file.abap_1_2", "patch_line_file.abap_10_1",
    "patch_line_file.abap_11_1", "patch_line_file.abapx_1_1"].map(id => ({ id: id.replace("file.abap", () => file), checked: false }));
  const sections = ["patch_section_file.abap_1", "patch_section_file.abap_10", "patch_section_file.abap_11",
    "patch_section_file.abapx_1"].map(id => ({ id: id.replace("file.abap", () => file), checked: false }));
  const files = [{ id: `patch_file_${file}`, checked: false }];
  const context = loadUi({ document: {
    addEventListener() {},
    getElementById(id) { return [...files, ...sections].find(input => input.id === id) || null },
    querySelectorAll(selector) {
      const match = selector.match(/^input\[id\^='((?:[^'\\]|\\.)+)'\]$/);
      assert.ok(match, selector);
      return [...lines, ...sections].filter(input => input.id.startsWith(match[1].replace(/\\(.)/g, "$1")));
    }
  } });
  const patch = new context.Patch();
  const submissions = [];
  context.submitSapeventForm = (params, action) => submissions.push({
    action, fields: Object.keys(params), selected: Array.from(params.selected)
  });
  return { patch, files, lines, sections, submissions };
}

test("section 1 changes only its own lines, including the submitted selection", () => {
  const { patch, lines, sections, submissions } = page();
  sections[0].checked = true;
  patch.onClickSectionCheckbox({ srcElement: { ...sections[0], nodeName: "INPUT" } });
  assert.deepEqual(lines.map(line => line.checked), [true, true, false, false, false]);
  patch.submitPatch("patch_stage");
  assert.deepEqual(submissions[0], { action: "patch_stage", fields: ["selected"],
    selected: lines.slice(0, 2).map(line => line.id) });
  patch.onClickSectionCheckbox({ srcElement: { ...sections[0], checked: false, nodeName: "INPUT" } });
  assert.ok(lines.every(line => !line.checked));
});

test("file toggle updates every section and line in that file", () => {
  const { patch, lines, sections } = page();
  patch.onClickFileCheckbox({ srcElement: { id: "patch_file_file.abap", checked: true, nodeName: "INPUT" } });
  assert.ok(lines.slice(0, 4).every(line => line.checked));
  assert.ok(sections.slice(0, 3).every(section => section.checked));
  assert.equal(lines[4].checked, false);
  assert.equal(sections[3].checked, false);
});

test("file toggle handles characters that are special in a selector string", () => {
  for (const file of ["it's.abap", "back\\slash.abap", "#ns#file.abap"]) {
    const { patch, lines, sections } = page(file);
    patch.onClickFileCheckbox({ srcElement: { id: `patch_file_${file}`, checked: true, nodeName: "INPUT" } });
    assert.deepEqual(lines.map(line => line.checked), [true, true, true, true, false], file);
    assert.deepEqual(sections.map(section => section.checked), [true, true, true, false], file);
  }
});

test("file and section show whether all, some or none of their lines are ticked", () => {
  const { patch, files, lines, sections } = page();
  const state = input => input.indeterminate ? "some" : input.checked ? "all" : "none";
  const states = () => [files[0], ...sections.slice(0, 2)].map(state);
  const clickLine = index => {
    lines[index].checked = !lines[index].checked;
    patch.onClickLineCheckbox({ srcElement: Object.assign(lines[index], { nodeName: "INPUT" }) });
  };

  files[0].checked = true;
  patch.onClickFileCheckbox({ srcElement: Object.assign(files[0], { nodeName: "INPUT" }) });
  assert.deepEqual(states(), ["all", "all", "all"]);
  clickLine(0);
  assert.deepEqual(states(), ["some", "some", "all"]);
  clickLine(1);
  assert.deepEqual(states(), ["some", "none", "all"]);
  clickLine(2);
  clickLine(3);
  assert.deepEqual(states(), ["none", "none", "none"]);
});

test("file and section reflect the lines that are already ticked when the page opens", () => {
  const { patch, files, lines, sections } = page();
  lines[0].checked = lines[1].checked = true;
  patch.updateParentCheckboxes(lines);
  assert.equal(files[0].indeterminate, true);
  assert.equal(sections[0].checked, true);
  assert.equal(sections[0].indeterminate, false);
  assert.equal(sections[1].checked, false);
});

test("every action that renders the page again sends the selection", () => {
  const listeners = {};
  const element = id => ({ id, addEventListener(type, listener) { listeners[id] = listener } });
  const lines = [{ id: "patch_line_1_1_1", checked: true }, { id: "patch_line_1_1_2", checked: false }];
  const context = loadUi({ document: {
    addEventListener() {},
    querySelector(selector) {
      return selector === "html" ? { scrollTop: 0 } : element(selector.slice(1));
    },
    querySelectorAll(selector) {
      if (selector === "input[id^='patch_line']") return lines;
      assert.equal(selector, "a[id^='refresh'], a[id^='toggle_']");
      return [element("refresh_all"), element("toggle_hidden_chars")];
    }
  } });
  const submissions = [];
  context.submitSapeventForm = (params, action) => submissions.push([action, Array.from(params.selected)]);
  new context.Patch().registerStagePatch();
  listeners.stage();
  listeners.refresh_all();
  listeners.toggle_hidden_chars();
  assert.deepEqual(submissions, [
    ["patch_stage", ["patch_line_1_1_1"]],
    ["refresh_all", ["patch_line_1_1_1"]],
    ["toggle_hidden_chars", ["patch_line_1_1_1"]]
  ]);
});
