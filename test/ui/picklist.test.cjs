const assert = require('node:assert/strict');
const test = require('node:test');
const loadUi = require('./load-ui.cjs');

// With texts, the picklist has a search field and one entry per text
function picker(disabled = [], webgui = false, texts = null) {
  const document = { activeElement: { nodeName: 'BODY' }, documentElement: { clientHeight: 100 }, addEventListener() {},
    createEvent() { return { initEvent(name, bubbles) { this.bubbles = bubbles; } }; },
    querySelector(selector) {
      if (selector === '.picklist .main') return main;
      if (selector.startsWith('label')) return radios.find(r => selector.includes(r.id)).nextElementSibling;
      return picklist;
    },
    querySelectorAll(selector) {
      if (selector === "input[type='radio']") return radios;
      if (selector.startsWith("input[type='submit']") && !webgui) return [main];
      if (selector.startsWith('form a') && webgui) return [main];
      return [];
    },
    getElementById(id) {
      if (texts && id === 'picklist-search') return search;
      if (texts && id === 'picklist-no-match') return noMatch;
      return radios.find(radio => radio.id === id) || null;
    } };
  const noMatch = { style: { display: 'none' } };
  const search = { nodeName: 'INPUT', value: '', addEventListener(name, fn) { this[name] = fn; },
    focus() { document.activeElement = this; }, select() { this.selected = true; } };
  const list = { style: {}, offsetWidth: 200, offsetHeight: 90, appendChild() {}, classList: { contains: name => name === 'radio-container' } };
  const main = { type: webgui ? '' : 'submit', value: 'Choose', text: 'Choose', title: '', href: webgui ? '#' : undefined,
    getAttribute(name) { return webgui && name === 'data-sapevent' ? 'choose' : null; },
    form: { action: 'sapevent:choose', getAttribute(name) { return this[name]; }, submit() { clicks++; } },
    formAction: 'sapevent:choose',
    nodeName: webgui ? 'A' : 'INPUT', contains(element) { return element === main; },
    click() {
      const event = { target: main, preventDefault() { this.stopped = true; }, stopPropagation() {} };
      if (capture.click) capture.click(event);
      if (!event.stopped) clicks++;
    } };
  const capture = {};
  let clicks = 0, scrolls = 0;
  const listeners = {};
  const radios = (texts || ['', '', '']).map((text, index) => {
    let checked = false;
    const radio = { type: 'radio',
      click() { this.dispatchEvent({ bubbles: true }); },
      dispatchEvent(event) {
        event.target = this;
        if (capture.click) capture.click(event);
        this.checked = true; // inline onclick on the rendered radio
        if (event.bubbles && listeners.click) listeners.click(event);
      },
      id: `radio${index}`, parentNode: list, disabled: disabled.includes(index),
      get checked() { return checked; },
      set checked(value) {
        if (value) radios.forEach(other => { if (other !== radio) other.checked = false; });
        checked = value;
      } };
    radio.nextElementSibling = { nodeName: 'LABEL', textContent: text, style: {},
      attrs: {}, setAttribute(name, value) { this.attrs[name] = value; },
      getAttribute(name) { return name === 'for' ? radio.id : this.attrs[name]; },
      contains(element) { return element === this; },
      focus() { document.activeElement = this; },
      click() { radio.click(); },
      getBoundingClientRect() { return { top: 110, bottom: 120 }; },
      scrollIntoView() { scrolls++; } };
    return radio;
  });
  const picklist = { addEventListener(name, fn, useCapture) { (useCapture ? capture : listeners)[name] = fn; },
    querySelectorAll() { return radios; },
    contains(element) { return element === search || radios.some(radio => radio.nextElementSibling === element); },
    querySelector(selector) {
      if (selector === '.main' || !webgui && selector === 'input[type="submit"].main') {
        return main;
      }
      return null;
    } };
  const context = loadUi({ document });
  context.CommandPalette.isVisible = () => false;
  context.enablePicklistNavigation();
  function key(key, modifiers = {}) {
    let prevented = false;
    context.gKeyboard.dispatch('keydown', { key, ...modifiers,
      preventDefault() { this.defaultPrevented = prevented = true; } });
    return prevented;
  }
  function type(text) {
    search.focus();
    search.value = text;
    search.input();
    return radios.filter(radio => radio.nextElementSibling.style.display !== 'none')
      .map(radio => radio.nextElementSibling.textContent);
  }
  return { radios, document, context, key, type, search, noMatch, main, list, clicks: () => clicks, scrolls: () => scrolls,
    selected: () => radios.findIndex(radio => radio.checked) };
}

test('arrows mark entries without submitting, stop at boundaries, and Enter chooses', () => {
  const p = picker();
  assert.equal(p.key('ArrowDown'), true);
  assert.equal(p.selected(), 0);
  assert.equal(p.document.activeElement, p.radios[0].nextElementSibling);
  p.key('ArrowDown', { repeat: true });
  assert.equal(p.selected(), 1);
  p.key('ArrowDown'); p.key('ArrowDown');
  assert.equal(p.selected(), 2);
  p.key('ArrowUp');
  assert.equal(p.selected(), 1);
  assert.equal(p.clicks(), 0);
  assert.ok(p.scrolls() > 0);
  assert.equal(p.key('Enter'), true);
  assert.equal(p.clicks(), 1);
  p.key('Enter', { repeat: true });
  assert.equal(p.clicks(), 1);
});

test('mouse selection continues with arrows; Up starts at the last entry', () => {
  const p = picker();
  p.key('ArrowUp');
  assert.equal(p.selected(), 2);
  p.radios[0].nextElementSibling.click();
  p.key('Down');
  assert.equal(p.selected(), 1);
  p.key('Up'); p.key('Up');
  assert.equal(p.selected(), 0);
});

test('Tab-focused labels can be marked with Space or chosen with Enter', () => {
  const p = picker();
  p.radios[1].nextElementSibling.focus();
  p.key(' ');
  assert.equal(p.selected(), 1);
  assert.equal(p.clicks(), 0);
  p.radios[2].nextElementSibling.focus();
  p.key('Enter');
  assert.equal(p.selected(), 2);
  assert.equal(p.clicks(), 1);
});

test('disabled entries are skipped and an entirely disabled list is left alone', () => {
  const p = picker([1]);
  p.key('ArrowDown'); p.key('ArrowDown');
  assert.equal(p.selected(), 2);
  assert.equal(picker([0, 1, 2]).key('ArrowDown'), false);
});

test('fields, modified keys, and command palettes retain their keys', () => {
  const p = picker();
  for (const modifier of ['ctrlKey', 'altKey', 'metaKey', 'shiftKey', 'defaultPrevented']) {
    assert.equal(p.key('ArrowDown', { [modifier]: true }), false);
  }
  for (const nodeName of ['INPUT', 'TEXTAREA', 'SELECT', 'BUTTON', 'A']) {
    p.document.activeElement = { nodeName };
    assert.equal(p.key('ArrowDown'), false);
  }
  p.document.activeElement = { nodeName: 'BODY' };
  p.context.CommandPalette.isVisible = () => true;
  assert.equal(p.key('ArrowDown'), false);
  assert.equal(p.selected(), -1);
});

test('an in-page picker accepts arrows from the page behind it; another modal blocks them', () => {
  const p = picker();
  const originalGet = p.document.getElementById;
  p.document.getElementById = id => id === 'modal' ? { contains() { return true; } } : originalGet(id);
  p.document.activeElement = { nodeName: 'A' };
  assert.equal(p.key('ArrowDown'), true);
  assert.equal(p.selected(), 0);
  p.document.getElementById = id => id === 'modal' ? { contains() { return false; } } : originalGet(id);
  assert.equal(p.key('ArrowDown'), false);
  assert.equal(p.selected(), 0);
});

test('pages without a picklist do not register navigation', () => {
  const context = loadUi({ document: { addEventListener() {}, querySelector() { return null; } } });
  const count = (context.gKeyboard.handlers.keydown || []).length;
  context.enablePicklistNavigation();
  assert.equal((context.gKeyboard.handlers.keydown || []).length, count);
});

// Unlike desktop controls, WebGUI renders Choose as a form-submitting link.
test('Enter activates the WebGUI Choose link after arrow navigation', () => {
  const p = picker([], true);
  p.key('ArrowDown');
  p.key('ArrowDown');
  assert.equal(p.key('Enter'), true);
  assert.equal(p.selected(), 1);
  assert.equal(p.clicks(), 1);
  p.key('Enter', { repeat: true });
  assert.equal(p.clicks(), 1);
});

test('the list has one Tab stop that follows mouse and arrow selection', () => {
  const p = picker();
  const stops = () => p.radios.map(radio => radio.nextElementSibling.getAttribute('tabindex'));
  assert.deepEqual(stops(), ['0', '-1', '-1']);
  p.key('ArrowDown'); p.key('ArrowDown');
  assert.deepEqual(stops(), ['-1', '0', '-1']);
  p.radios[2].nextElementSibling.click();
  assert.deepEqual(stops(), ['-1', '-1', '0']);
  assert.equal(p.key('Tab'), false); // native Tab now goes straight to Choose
  assert.equal(p.key('Tab', { shiftKey: true }), false);
});

test('disabled entries are never Tab stops', () => {
  const p = picker([0]);
  assert.deepEqual(p.radios.map(radio => radio.nextElementSibling.getAttribute('tabindex')), ['-1', '0', '-1']);
});

const branches = ['main (HEAD)', 'perf/ttyp-texts', 'fix/ttyp-perf', 'feat/Search', '+ create new ...'];

test('the search shows entries containing all words in any order and case', () => {
  const p = picker([], false, branches);
  assert.deepEqual(p.type('TTYP perf'), ['perf/ttyp-texts', 'fix/ttyp-perf']);
  assert.deepEqual(p.type('search'), ['feat/Search']);
  assert.deepEqual(p.type(' create '), ['+ create new ...']);
  assert.deepEqual(p.type('tyx'), []); // not fuzzy, unlike the command palette
  assert.deepEqual(p.type(''), branches);
});

test('the first entry has the focus and Ctrl+F goes to the search', () => {
  const p = picker([0], false, branches);
  assert.equal(p.document.activeElement, p.radios[1].nextElementSibling);
  assert.equal(p.key('f'), false);
  assert.equal(p.key('f', { ctrlKey: true, altKey: true }), false); // AltGr
  assert.equal(p.key('g', { ctrlKey: true }), false);
  assert.equal(p.document.activeElement, p.radios[1].nextElementSibling);
  for (const key of ['f', 'F']) { // F with Caps Lock
    p.radios[1].nextElementSibling.focus();
    assert.equal(p.key(key, { ctrlKey: true }), true);
    assert.equal(p.document.activeElement, p.search);
  }
  assert.equal(p.search.selected, true);
});

test('Ctrl+F is left alone while the command palette is open', () => {
  const p = picker([], false, branches);
  p.context.CommandPalette.isVisible = () => true;
  assert.equal(p.key('f', { ctrlKey: true }), false);
});

test('the search selects the first match, so a hidden entry is never chosen', () => {
  const p = picker([], false, branches);
  p.radios[0].checked = true;
  p.type('ttyp');
  assert.equal(p.selected(), 1);
  assert.deepEqual(p.radios.map(radio => radio.nextElementSibling.getAttribute('tabindex')), ['-1', '0', '-1', '-1', '-1']);
  p.main.click();
  assert.equal(p.clicks(), 1);
});

test('the search skips disabled entries and only shows no-match when nothing matches', () => {
  const p = picker([1], false, branches);
  p.type('ttyp');
  assert.equal(p.selected(), 2);
  p.type('texts'); // only the disabled entry matches
  assert.equal(p.selected(), -1);
  assert.equal(p.noMatch.style.display, 'none');
  assert.equal(p.key('Enter'), true);
  p.main.click();
  assert.equal(p.clicks(), 0);
});

for (const webgui of [false, true]) {
  test(`without a match neither Enter nor the main command choose anything (webgui=${webgui})`, () => {
    const p = picker([], webgui, branches);
    p.radios[0].checked = true;
    p.type('nothing like that');
    assert.equal(p.selected(), -1);
    assert.equal(p.noMatch.style.display, '');
    assert.equal(p.key('Enter'), true); // no implicit form submit either
    p.main.click();
    assert.equal(p.clicks(), 0);
    p.type('main');
    assert.equal(p.noMatch.style.display, 'none');
    p.key('Enter');
    assert.equal(p.clicks(), 1);
  });
}

test('arrows move within the matches while the focus stays in the search', () => {
  const p = picker([], false, branches);
  p.radios[0].checked = true;
  p.type('e');
  assert.equal(p.selected(), 0); // (HEAD)
  p.type('ttyp');
  p.key('ArrowDown');
  assert.equal(p.selected(), 2);
  p.key('ArrowDown');
  assert.equal(p.selected(), 2);
  p.key('ArrowUp'); p.key('ArrowUp');
  assert.equal(p.selected(), 1);
  assert.equal(p.document.activeElement, p.search);
  assert.equal(p.key(' '), false); // typed as text
  assert.equal(p.key('Enter'), true);
  assert.equal(p.clicks(), 1);
  p.key('Enter', { repeat: true });
  assert.equal(p.clicks(), 1);
});

test('the list keeps its width, and its height inside a modal up to the viewport', () => {
  // Full-page picklist: width stays fixed, height shrinks freely
  const full = picker([], false, branches);
  full.type('ttyp');
  assert.equal(full.list.style.minWidth, '200px');
  assert.equal(full.list.style.minHeight, undefined);

  // Short modal: keeps full height while typing
  const shortModal = picker([], false, branches);
  shortModal.document.documentElement.clientHeight = 500;
  const origGet = shortModal.document.getElementById;
  shortModal.document.getElementById = id => id === 'modal'
    ? { contains: () => true, scrollHeight: 200 } : origGet(id);
  shortModal.type('ttyp');
  shortModal.list.offsetHeight = 40;
  shortModal.type('');
  assert.equal(shortModal.list.style.minWidth, '200px');
  assert.equal(shortModal.list.style.minHeight, '90px');

  // Tall modal: caps minHeight so action buttons stay in the viewport
  const tallModal = picker([], false, branches);
  tallModal.document.documentElement.clientHeight = 500;
  tallModal.list.offsetHeight = 1500;
  const origTallGet = tallModal.document.getElementById;
  tallModal.document.getElementById = id => id === 'modal'
    ? { contains: () => true, scrollHeight: 1610 } : origTallGet(id);
  tallModal.type('ttyp');
  assert.equal(tallModal.list.style.minWidth, '200px');
  assert.equal(tallModal.list.style.minHeight, '390px');
});

test('injected link-hint codes do not pollute search matching', () => {
  const p = picker([], false, branches);
  p.radios[0].nextElementSibling.textContent += '11';
  assert.deepEqual(p.type('11'), []);
});

test('spurious input events with an unchanged query keep the current selection', () => {
  const p = picker([], false, branches);
  p.radios[2].checked = true;
  p.search.input(); // e.g. IE11 firing input on focus/blur of a placeholder input
  assert.equal(p.selected(), 2);
});

test('Enter confirms the radio selected by a non-bubbling link hint click', () => {
  const p = picker([], false, branches);
  p.radios[0].checked = true;
  new p.context.LinkHints('f').hintActivate({ parent: p.radios[2] });
  assert.equal(p.selected(), 2);
  assert.equal(p.clicks(), 0);
  assert.equal(p.document.activeElement, p.radios[2].nextElementSibling);
  assert.equal(p.radios[2].nextElementSibling.getAttribute('tabindex'), '0');
  p.key('Enter');
  assert.equal(p.selected(), 2);
  assert.equal(p.clicks(), 1);
});

test('palette radio commands follow the current search even after enumeration', () => {
  const p = picker([], false, branches);
  const [, main, perf, fix] = p.context.enumerateUiActions();
  p.type('ttyp');
  assert.equal(main.isAvailable(), false);
  assert.equal(perf.isAvailable(), true);
  main.action();
  assert.equal(p.selected(), 1);
  fix.action();
  assert.equal(p.selected(), 2);
  assert.equal(p.document.activeElement, p.radios[2].nextElementSibling);
  p.type('');
  assert.equal(main.isAvailable(), true);
});

for (const webgui of [false, true]) {
  test(`palette Choose respects the selection guard (webgui=${webgui})`, () => {
    const p = picker([], webgui, branches);
    const choose = p.context.enumerateUiActions().find(cmd => cmd.title.trim() === 'Choose');
    p.type('no results');
    choose.action();
    assert.equal(p.clicks(), 0);
    p.context.gSapeventNavPending = false;
    p.type('ttyp');
    choose.action();
    assert.equal(p.clicks(), 1);
    assert.equal(p.context.gSapeventNavPending, true);
  });
}
