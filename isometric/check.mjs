// Does the isometric demo do what it says, in a real browser?
//
//   make isometric             (from the demos root: builds and bundles)
//   node isometric/check.mjs [port]
//
// Serves public/ itself and drives headless Chrome (puppeteer-core from
// $HOME/node_modules). Checks: the scene draws one mark per flare node (252)
// and one link per non-root node (251); "Turn right" and "Turn left" each
// animate the camera a quarter turn (the azimuth is read from the SVG during
// and after the turn), through the four isometric viewpoints and back; the
// same elements are kept through a turn (keyed redraw, not a rebuild), while
// their order changes; no page errors. Screenshots go to screenshots/.
import { createServer } from 'node:http';
import { readFileSync, mkdirSync } from 'node:fs';
import { createRequire } from 'node:module';
import { dirname, extname, join, normalize } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const require = createRequire(join(process.env.HOME, 'node_modules/'));
const puppeteer = require('puppeteer-core');
const CHROME = process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
const PORT = Number(process.argv[2] || 4183);
const shots = join(here, 'screenshots');
mkdirSync(shots, { recursive: true });

const types = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.json': 'application/json' };
const server = createServer((request, response) => {
  const path = normalize(decodeURIComponent(new URL(request.url, 'http://x').pathname));
  try {
    const body = readFileSync(join(here, 'public', path === '/' ? 'index.html' : path));
    response.writeHead(200, { 'content-type': types[extname(path)] || 'text/html' }).end(body);
  } catch { response.writeHead(404).end(); }
}).listen(PORT, '127.0.0.1');

let failures = 0;
const expect = (holds, words) => { if (!holds) failures++; console.log(`  ${holds ? 'pass' : 'FAIL'}  ${words}`); };
const pause = (ms) => new Promise((r) => setTimeout(r, ms));
const browser = await puppeteer.launch({ executablePath: CHROME, headless: 'new' });
try {
  const page = await browser.newPage();
  const problems = [];
  page.on('pageerror', (e) => problems.push(e.message));
  page.on('console', (m) => { if (m.type() === 'error') problems.push(m.text()); });
  page.on('response', (r) => { if (r.status() >= 400) problems.push(`${r.status()} ${r.url()}`); });
  await page.setViewport({ width: 1280, height: 1100, deviceScaleFactor: 2 });
  await page.goto(`http://127.0.0.1:${PORT}/`, { waitUntil: 'networkidle0' });
  await page.waitForSelector('#stage svg g.mark');

  const azimuth = () => page.$eval('#stage svg', (s) => Number(s.getAttribute('data-azimuth')));
  const viewpoint = () => page.$eval('#viewpoint', (s) => s.textContent);
  const order = () => page.$$eval('#stage g.marks > g.mark', (gs) => gs.map((g) => g.querySelector('title').textContent));
  const tag = () => page.evaluate(() => { document.querySelectorAll('#stage g.mark').forEach((g, i) => { g.dataset.born = String(i); }); });
  const untagged = () => page.$$eval('#stage g.mark', (gs) => gs.filter((g) => g.dataset.born === undefined).length);
  const shot = (name) => page.screenshot({ path: join(shots, name + '.png') });

  const marks = await page.$$eval('#stage g.mark', (gs) => gs.length);
  const links = await page.$$eval('#stage g.links path', (ps) => ps.length);
  expect(marks === 252, `one mark per flare node (${marks})`);
  expect(links === 251, `one link per non-root node (${links})`);
  expect(await azimuth() === 45 && (await viewpoint()).includes('south-east'), 'starts from the south-east, azimuth 45');
  await shot('isometric-south-east');

  const sequence = [];
  for (const [button, expected, name] of [['#turn-right', 135, 'south-west'], ['#turn-right', 225, 'north-west'], ['#turn-right', 315, 'north-east'], ['#turn-right', 45, 'south-east'], ['#turn-left', 315, 'north-east']]) {
    await tag();
    const before = await order();
    const start = await azimuth();
    await page.click(button);
    await pause(450);
    const during = await azimuth();
    if (sequence.length === 0) await shot('isometric-mid-turn');
    await page.waitForFunction(() => document.querySelector('#viewpoint')?.dataset.turning === 'false', { timeout: 5000 });
    await pause(50);
    const after = await azimuth();
    const turnedBy = ((during - start) + 360) % 360;
    const strictlyBetween = button === '#turn-right' ? (turnedBy > 1 && turnedBy < 89) : (turnedBy > 271 && turnedBy < 359);
    expect(strictlyBetween, `${button}: mid-turn the camera is between viewpoints (${start} -> ${during})`);
    expect(after === expected && (await viewpoint()).includes(name), `${button}: ends at azimuth ${expected}, seen from the ${name} (${after})`);
    expect(await untagged() === 0, `${button}: the same 252 elements, moved, not rebuilt`);
    const reordered = (await order()).some((t, i) => t !== before[i]);
    expect(reordered, `${button}: drawn in a new back-to-front order`);
    sequence.push(name);
    if (button === '#turn-right') await shot(`isometric-${name}`);
  }
  expect(problems.length === 0, `no page errors${problems.length ? ': ' + problems.join(' | ') : ''}`);
} finally {
  await browser.close();
  server.close();
}
console.log(failures === 0 ? '\nall checks pass' : `\n${failures} check(s) failed`);
process.exit(failures === 0 ? 0 : 1);
