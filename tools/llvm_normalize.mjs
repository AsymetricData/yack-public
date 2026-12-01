#!/usr/bin/env node

import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

export function normalize(text) {
  const lines = text.split('\n');

  const types = new Set();
  for (const line of lines) {
    const m = /^(%[-\w$.]+) = type\b/.exec(line);
    if (m) types.add(m[1]);
  }

  let inFunction = false;
  let names = new Map();
  let counter = 0;
  const id = (name) => {
    if (!names.has(name)) names.set(name, `v${counter++}`);
    return names.get(name);
  };

  return lines.map((line) => {
    if (!inFunction) {
      if (!/^define\b/.test(line)) return line;
      inFunction = true;
      names = new Map();
      counter = 0;
    }
    let out = line;

    const label = /^(\s*)([-A-Za-z$._0-9]+):/.exec(out);
    if (label) out = `${label[1]}${id(label[2])}:` + out.slice(label[0].length);
    out = out.replace(/%([-A-Za-z$._0-9]+)/g, (full, name) =>
      types.has(full) ? full : `%${id(name)}`);
    if (/^}\s*$/.test(line)) inFunction = false;
    return out;
  }).join('\n');
}

const isMain = process.argv[1] !== undefined
  && resolve(process.argv[1]) === fileURLToPath(import.meta.url);
if (isMain) {
  process.stdout.write(normalize(readFileSync(0, 'utf8')));
}
