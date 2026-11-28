// Run org-sm-webcapture's generated JavaScript against a fake browser and
// print what it did as JSON, so ERT can assert on behaviour, not source text.
//   node webcapture-harness.js bookmarklet JS-FILE SELECTION CLIPBOARD|- open|blocked
//   node webcapture-harness.js pad SCRIPT-FILE
const fs = require('node:fs');
const vm = require('node:vm');

function fakeWindow() {
  const listeners = [];
  const win = {
    URL,
    alerts: [],
    addEventListener: (type, fn) => listeners.push([type, fn]),
    removeEventListener: (type, fn) => {
      const i = listeners.findIndex(([t, f]) => t === type && f === fn);
      if (i >= 0) listeners.splice(i, 1);
    },
    alert: msg => win.alerts.push(msg),
  };
  win.window = win;
  // Deliver a message to every listener present at dispatch time.
  const dispatch = event => listeners.filter(([t]) => t === 'message')
    .forEach(([, fn]) => fn(event));
  return { win, listeners, dispatch };
}

async function bookmarklet(file, selection, clipboard, mode) {
  const { win, listeners, dispatch } = fakeWindow();
  const posted = [];
  const popup = { postMessage: (data, origin) => posted.push([data, origin]) };
  let opened = null;
  Object.assign(win, {
    getSelection: () => selection,
    navigator: { clipboard: { readText: async () => {
      if (clipboard === '-') throw new Error('denied');
      return clipboard;
    } } },
    location: { href: 'https://src.example/a' },
    document: { title: 'Src title' },
    open: (url, name) => { opened = [url, name]; return mode === 'blocked' ? null : popup; },
  });
  const js = fs.readFileSync(file, 'utf8').replace(/^javascript:/, '');
  await vm.runInNewContext(js, vm.createContext(win));
  // A stranger's ready must be ignored; the popup's first ready triggers one
  // send, and a second ready (the post-save page) must not resend.
  dispatch({ source: {}, data: 'org-sm-ready' });
  dispatch({ source: popup, data: 'org-sm-ready' });
  dispatch({ source: popup, data: 'org-sm-ready' });
  return { opened, posted, alerts: win.alerts, listenersLeft: listeners.length };
}

function pad(file) {
  const { win, dispatch } = fakeWindow();
  const field = name => ({ name, value: '', addEventListener() {} });
  const elements = { url: field('url'), title: field('title'), body: field('body') };
  const form = {
    elements, submits: 0,
    appendChild: el => { elements[el.name] = el; },
    submit() { form.submits += 1; },
  };
  const readies = [];
  win.opener = { postMessage: (data, origin) => readies.push([data, origin]) };
  win.document = { forms: [form], createElement: () => field('') };
  vm.runInNewContext(fs.readFileSync(file, 'utf8'), vm.createContext(win));
  const values = () => Object.fromEntries(
    Object.entries(elements).map(([k, el]) => [k, el.value]));
  const msg = { url: 'https://src.example/a', title: 'T', body: '', clip: 'C' };
  dispatch({ data: { ...msg, t: 'wrong' } });
  const afterWrong = form.submits;
  dispatch({ data: 'org-sm-ready' });
  dispatch({ data: { ...msg, t: 'tok' } });
  return { readies, afterWrong, submits: form.submits, fields: values() };
}

(async () => {
  const [mode, ...args] = process.argv.slice(2);
  const result = mode === 'pad' ? pad(...args) : await bookmarklet(...args);
  process.stdout.write(JSON.stringify(result));
})().catch(err => { console.error(err); process.exit(1); });
