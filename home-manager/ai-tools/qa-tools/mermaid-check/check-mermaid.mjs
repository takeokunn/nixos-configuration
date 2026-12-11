import { readFile } from 'node:fs/promises';
import { JSDOM } from 'jsdom';

const dom = new JSDOM('<!doctype html><html><body></body></html>');
globalThis.window = dom.window;
globalThis.document = dom.window.document;
Object.defineProperty(globalThis, 'navigator', { value: dom.window.navigator });
const { default: mermaid } = await import('mermaid');
mermaid.initialize({ startOnLoad: false });

if (process.argv.length !== 3) {
  console.error('usage: qa-mermaid-check <Markdown>');
  process.exit(2);
}
const lines = (await readFile(process.argv[2], 'utf8')).split(/\r?\n/);
let fence = null;
let block = [];
let count = 0;
let failed = 0;
for (const line of lines) {
  if (fence === null) {
    const match = line.match(/^ {0,3}(`{3,}|~{3,})\s*([^\s`]*)/);
    if (match) fence = { char: match[1][0], length: match[1].length, mermaid: match[2] === 'mermaid' };
  } else if (new RegExp(`^ {0,3}${fence.char}{${fence.length},}\\s*$`).test(line)) {
    if (fence.mermaid) {
      count++;
      try {
        await mermaid.parse(block.join('\n'));
        console.log(`block ${count}: ok`);
      } catch (error) {
        failed++;
        console.log(`block ${count}: NG: ${error.message.replace(/\s*\n\s*/g, ' ')}`);
      }
    }
    fence = null;
    block = [];
  } else if (fence.mermaid) block.push(line);
}
if (fence?.mermaid) {
  count++;
  failed++;
  console.log(`block ${count}: NG: unclosed fence`);
}
console.log(`${count} blocks, ${failed} NG`);
if (failed) process.exitCode = 1;
