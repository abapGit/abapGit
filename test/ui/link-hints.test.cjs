const assert = require('node:assert/strict');
const test = require('node:test');
const loadUi = require('./load-ui.cjs');

function node(nodeName, attrs = {}) {
  const classes = new Set();
  return Object.assign({
    nodeName, children: [], dataset: {},
    classList: {
      add(value) { classes.add(value); },
      remove(value) { classes.delete(value); },
      contains(value) { return classes.has(value); }
    },
    appendChild(child) { this.children.push(child); child.parentNode = this; },
    removeChild(child) { this.children.splice(this.children.indexOf(child), 1); child.parentNode = null; },
    insertAdjacentElement(position, child) { this.appendChild(child); },
    matches(selector) { return selector === ':disabled' && (this.disabled || this.disabledByFieldset); }
  }, attrs);
}

function page(targets, modalTargets = null) {
  let modal = modalTargets === null ? null : { querySelectorAll() { return modalTargets; } };
  const context = loadUi({ document: {
    addEventListener() {}, activeElement: { nodeName: 'BODY' },
    getElementById(id) { return id === 'modal' ? modal : null; },
    querySelectorAll() { return targets; },
    createEvent() { return { initEvent() {} }; }, createElement(name) { return node(name.toUpperCase()); }
  } });
  const hints = new context.LinkHints('f');
  const actions = [];
  hints.hintActivate = hint => actions.push(hint.parent);
  context.submitSapeventForm = () => actions.push('clipboard');
  function key(key) { hints.handleKey({ key, preventDefault() {} }); }
  return { context, hints, key, actions,
    setModal(targets) { modal = targets === null ? null : { querySelectorAll() { return targets; } }; } };
}

test('partial hint filters labels; reopening removes old containers and includes new targets', () => {
  const targets = Array.from({ length: 12 }, () => node('A'));
  const p = page(targets);
  p.key('f');
  p.key('2');
  assert.equal(p.hints.hintsMap[10].container.classList.contains('nodisplay'), true);
  assert.equal(p.hints.hintsMap[20].pendingSpan.innerText, '2');
  assert.equal(p.hints.hintsMap[20].remainingSpan.innerText, '0');
  p.key('f');
  assert.equal(p.hints.areHintsDisplayed, false);
  targets.push(node('A'));
  p.key('f');
  assert.equal(p.hints.pendingPath, '');
  assert.equal(p.hints.hintsMap.last, 22);
  for (const target of targets) assert.equal(target.children.length, 1);
  p.key('1'); p.key('0');
  assert.deepEqual(p.actions, [targets[0]]);
});

for (const cancel of ['x', 'f']) {
  test(`cancelling copy hints with ${cancel} does not copy on the next activation`, () => {
    const target = node('A', { firstChild: { textContent: 'text' } });
    const p = page([target]);
    p.key('y'); p.key('f'); p.key(cancel);
    assert.equal(p.hints.areHintsDisplayed, false);
    p.key('f'); p.key('1');
    assert.deepEqual(p.actions, [target]);
    assert.equal(p.hints.yankModeActive, false);
  });
}

// A copy of a link as deployHintContainers leaves it: optional icon, text, hint code
function link(text, attrs = {}) {
  return node('A', Object.assign({ cloneNode() {
    const hint = { textContent: '12' };
    const clone = { textContent: text + hint.textContent, querySelectorAll: () => [hint] };
    hint.parentNode = { removeChild() { clone.textContent = text; } };
    return clone;
  } }, attrs));
}

for (const [name, target, expected] of [
  ['a text field copies its value', node('INPUT', { type: 'text', value: 'ZCL_FOO' }), 'ZCL_FOO'],
  ['a text area copies its value', node('TEXTAREA', { value: 'message' }), 'message'],
  ['an icon link copies its text without the hint code', link(' Stage '), 'Stage'],
  ['an icon-only link copies its tooltip', link('', { title: 'Refresh' }), 'Refresh']
]) {
  test(`yanking ${name}`, () => {
    const p = page([target]);
    const copied = [];
    p.context.submitSapeventForm = (params, action) => copied.push([action, params.clipboard]);
    p.key('y'); p.key('f'); p.key('1');
    assert.deepEqual(copied, [['clipboard', expected]]);
    assert.equal(p.hints.yankModeActive, false);
  });
}

test('yanking an element without text copies nothing instead of failing in the backend', () => {
  const p = page([node('INPUT', { type: 'text', value: '' })]);
  let copies = 0;
  p.context.submitSapeventForm = () => copies++;
  p.key('y'); p.key('f'); p.key('1');
  assert.equal(copies, 0);
  assert.equal(p.hints.yankModeActive, false);
});

test('disabled controls, including fieldset descendants, have no hints', () => {
  const targets = [node('INPUT', { disabled: true }), node('INPUT', { disabledByFieldset: true }),
    node('INPUT', { type: 'hidden' }), node('I'), node('A')];
  const p = page(targets);
  p.key('f');
  assert.equal(p.hints.hintsMap.last - p.hints.hintsMap.first + 1, 1);
  assert.equal(p.hints.hintsMap[p.hints.hintsMap.first].parent, targets[4]);
});

test('a checkbox disabled after hint deployment cannot be toggled', () => {
  const p = page([]);
  const target = node('INPUT', { type: 'checkbox', disabled: true, checked: false, parentElement: { dispatchEvent() {} } });
  p.context.LinkHints.prototype.hintActivate.call(p.hints, { parent: target });
  assert.equal(target.checked, false);
});

test('empty pages can open and close hints without stale copy mode', () => {
  const p = page([]);
  p.key('y'); p.key('f'); p.key('1');
  assert.equal(p.hints.areHintsDisplayed, false);
  assert.equal(p.hints.yankModeActive, false);
});

for (const method of ['matches', 'msMatchesSelector']) {
  test(`disabled fieldset controls are guarded using ${method}`, () => {
    const p = page([]);
    const target = node('INPUT', { type: 'checkbox', disabledByFieldset: true, checked: false,
      parentElement: { dispatchEvent() { assert.fail('Disabled control must not dispatch a click'); } } });
    if (method === 'msMatchesSelector') {
      target.msMatchesSelector = target.matches;
      delete target.matches;
    }
    p.context.LinkHints.prototype.hintActivate.call(p.hints, { parent: target });
    assert.equal(target.checked, false);
  });
}

test('enabled checkboxes still toggle with and without a parent click handler', () => {
  const p = page([]);
  for (const handlesClick of [false, true]) {
    let clicks = 0;
    const target = node('INPUT', { type: 'checkbox', checked: false });
    target.parentElement = { dispatchEvent() {
      clicks++;
      if (handlesClick) target.checked = !target.checked;
    } };
    p.context.LinkHints.prototype.hintActivate.call(p.hints, { parent: target });
    assert.equal(target.checked, true);
    assert.equal(clicks, 1);
  }
});

test('cancelling a partial hint closes the dropdown opened by hints', () => {
  const p = page([node('A')]);
  const dropdown = node('LI');
  dropdown.classList.add('force-nav-hover');
  p.hints.activatedDropdown = dropdown;
  p.key('f'); p.key('x');
  assert.equal(dropdown.classList.contains('force-nav-hover'), false);
  assert.equal(p.hints.activatedDropdown, null);
});

test('hint code keys are consumed and the displayed state is visible to page shortcuts', () => {
  const targets = Array.from({ length: 12 }, () => node('A'));
  const p = page(targets);
  const prevented = [];
  const press = key => p.hints.handleKey({ key, preventDefault() { prevented.push(key); } });
  press('f');
  assert.equal(p.context.LinkHints.areHintsDisplayed, true);
  press('2');
  press('9'); // no hint 29: cancels, but the key was still meant for the hints
  assert.deepEqual(prevented, ['2', '9']);
  assert.equal(p.context.LinkHints.areHintsDisplayed, false);
  press('f'); press('1'); press('0');
  assert.deepEqual(prevented, ['2', '9', '1', '0']);
  assert.equal(p.context.LinkHints.areHintsDisplayed, false);
  assert.deepEqual(p.actions, [targets[0]]);
});

test('an open modal limits hints and their numbering to its own targets', () => {
  const background = Array.from({ length: 30 }, () => node('A'));
  const modal = [node('INPUT', { type: 'radio', nextElementSibling: node('LABEL') }), node('A')];
  const p = page(background.concat(modal), modal);
  p.key('f');
  assert.equal(p.hints.hintsMap.first, 1);
  assert.equal(p.hints.hintsMap.last, 2);
  assert.equal(p.hints.hintsMap[1].parent, modal[0]);
  assert.equal(p.hints.hintsMap[2].parent, modal[1]);
  for (const target of background) assert.equal(target.children.length, 0);
  p.key('2');
  assert.deepEqual(p.actions, [modal[1]]);
});

test('copy hints also stay within the modal', () => {
  const background = link('Background');
  const modal = link('Modal');
  const p = page([background, modal], [modal]);
  const copies = [];
  p.context.submitSapeventForm = params => copies.push(params.clipboard);
  p.key('y'); p.key('f'); p.key('1');
  assert.deepEqual(copies, ['Modal']);
  assert.equal(background.children.length, 0);
});

test('an empty modal never falls back to hints on the page behind it', () => {
  const background = node('A');
  const p = page([background], []);
  p.key('f'); p.key('1');
  assert.equal(background.children.length, 0);
  assert.deepEqual(p.actions, []);
});

test('filtered-out picklist radios receive no hints', () => {
  const hidden = node('INPUT', { type: 'radio', nextElementSibling: node('LABEL', { style: { display: 'none' } }) });
  const visible = node('INPUT', { type: 'radio', nextElementSibling: node('LABEL', { style: { display: '' } }) });
  const p = page([hidden, visible]);
  p.key('f');
  assert.equal(hidden.nextElementSibling.children.length, 0);
  assert.equal(visible.nextElementSibling.children.length, 1);
  assert.equal(p.hints.hintsMap.last - p.hints.hintsMap.first + 1, 1);
  assert.equal(p.hints.hintsMap[p.hints.hintsMap.first].parent, visible);
});

test('hint scope is refreshed when a modal opens and closes', () => {
  const background = node('A'), modal = node('A');
  const p = page([background, modal]);
  p.key('f'); p.key('f');
  p.setModal([modal]);
  p.key('f');
  assert.equal(background.children.length, 0);
  assert.equal(p.hints.hintsMap.last, 1);
  assert.equal(p.hints.hintsMap[1].parent, modal);
  p.key('f'); p.setModal(null); p.key('f');
  assert.equal(p.hints.hintsMap.last, 2);
  assert.equal(p.hints.hintsMap[1].parent, background);
});
