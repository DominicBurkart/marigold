import { spawn } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readdirSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';

export function findChrome() {
  const candidates = [process.env.MARIGOLD_CHROME, 'google-chrome', 'google-chrome-stable', 'chromium', 'chromium-browser'];
  const base = process.env.PLAYWRIGHT_BROWSERS_PATH;
  if (base && existsSync(base)) {
    for (const d of readdirSync(base).sort()) {
      const p = join(base, d, 'chrome-linux64', 'chrome');
      if (d.startsWith('chromium-') && existsSync(p)) { candidates.push(p); }
    }
  }
  return candidates.filter(Boolean);
}

async function runs(bin) {
  return await new Promise((resolve) => {
    const p = spawn(bin, ['--version'], { stdio: 'ignore' });
    p.on('error', () => resolve(false));
    p.on('exit', (code) => resolve(code === 0));
  });
}

export async function launch() {
  let bin = null;
  for (const c of findChrome()) { if (await runs(c)) { bin = c; break; } }
  if (!bin) { throw new Error('no Chrome or Chromium found (set MARIGOLD_CHROME)'); }
  const given = process.env.MARIGOLD_CHROME_PROFILE;
  const profile = given || mkdtempSync(join(tmpdir(), 'marigold-viewer-chrome-'));
  if (given) { mkdirSync(given, { recursive: true }); }
  const args = ['--headless=new', '--disable-gpu', '--remote-debugging-pipe', `--user-data-dir=${profile}`, '--no-first-run', '--no-default-browser-check', '--disable-component-update', '--disable-background-networking', '--disable-sync', '--disable-extensions', '--mute-audio', 'about:blank'];
  if (typeof process.getuid === 'function' && process.getuid() === 0) { args.unshift('--no-sandbox'); }
  const child = spawn(bin, args, { stdio: ['ignore', 'ignore', 'pipe', 'pipe', 'pipe'] });
  let stderr = '';
  child.stderr.on('data', (d) => { stderr += d; });
  const pending = new Map();
  const listeners = [];
  let id = 0;
  let buffer = '';
  child.stdio[4].on('data', (chunk) => {
    buffer += chunk.toString('utf8');
    let at;
    while ((at = buffer.indexOf('\0')) >= 0) {
      const text = buffer.slice(0, at);
      buffer = buffer.slice(at + 1);
      const msg = JSON.parse(text);
      if (msg.id !== undefined && pending.has(msg.id)) {
        const { resolve, reject } = pending.get(msg.id);
        pending.delete(msg.id);
        if (msg.error) { reject(new Error(msg.error.message)); } else { resolve(msg.result); }
      } else if (msg.method) {
        for (const l of listeners) { l(msg); }
      }
    }
  });
  const exited = new Promise((resolve) => child.on('exit', resolve));
  const send = (method, params = {}, sessionId) => new Promise((resolve, reject) => {
    const i = ++id;
    pending.set(i, { resolve, reject });
    child.stdio[3].write(JSON.stringify({ id: i, method, params, sessionId }) + '\0');
  });
  const browser = {
    bin,
    send,
    onEvent: (fn) => listeners.push(fn),
    async newPage(url) {
      const { targetId } = await send('Target.createTarget', { url: 'about:blank' });
      const { sessionId } = await send('Target.attachToTarget', { targetId, flatten: true });
      const call = (method, params = {}) => send(method, params, sessionId);
      await call('Page.enable');
      await call('Runtime.enable');
      await call('Accessibility.enable');
      const events = [];
      listeners.push((m) => { if (m.sessionId === sessionId) { events.push(m); } });
      const page = {
        sessionId, targetId, call, events,
        async goto(u) {
          const loaded = new Promise((resolve) => {
            const l = (m) => { if (m.sessionId === sessionId && m.method === 'Page.loadEventFired') { resolve(); } };
            listeners.push(l);
          });
          await call('Page.navigate', { url: u });
          await loaded;
        },
        async eval(expression) {
          const r = await call('Runtime.evaluate', { expression, returnByValue: true, awaitPromise: true });
          if (r.exceptionDetails) { throw new Error('page error: ' + (r.exceptionDetails.exception?.description || r.exceptionDetails.text)); }
          return r.result.value;
        },
        async waitFor(expression, what = expression, tries = 200) {
          for (let k = 0; k < tries; k++) {
            if (await page.eval(expression)) { return; }
            await new Promise((r) => setTimeout(r, 25));
          }
          throw new Error('timed out waiting for ' + what);
        },
        async mouseMove(x, y) { await call('Input.dispatchMouseEvent', { type: 'mouseMoved', x, y }); },
        async click(x, y) {
          await call('Input.dispatchMouseEvent', { type: 'mouseMoved', x, y });
          await call('Input.dispatchMouseEvent', { type: 'mousePressed', x, y, button: 'left', clickCount: 1 });
          await call('Input.dispatchMouseEvent', { type: 'mouseReleased', x, y, button: 'left', clickCount: 1 });
        },
        async key(key, modifiers = 0) {
          const codes = { ArrowDown: 40, ArrowUp: 38, ArrowLeft: 37, ArrowRight: 39, Home: 36, End: 35, Enter: 13, Escape: 27, Tab: 9, ' ': 32 };
          const vk = codes[key] ?? key.toUpperCase().charCodeAt(0);
          const text = key.length === 1 ? key : key === 'Enter' ? '\r' : undefined;
          await call('Input.dispatchKeyEvent', { type: 'rawKeyDown', key, windowsVirtualKeyCode: vk, modifiers, text });
          await call('Input.dispatchKeyEvent', { type: 'keyUp', key, windowsVirtualKeyCode: vk, modifiers });
        },
        async close() { await send('Target.closeTarget', { targetId }); }
      };
      if (url) { await page.goto(url); }
      return page;
    },
    async close() {
      try { await send('Browser.close'); } catch (e) { void e; }
      await Promise.race([exited, new Promise((r) => setTimeout(r, 3000))]);
      if (child.exitCode === null) { child.kill('SIGKILL'); }
      rmSync(profile, { recursive: true, force: true });
    },
    stderr: () => stderr
  };
  return browser;
}
