// Puts the examples of several extractions into one data.json, each with the Go written by hand
// for it, if any: the .go files in <hand dir>/<example>/, main.go first.
//
//   bun scripts/combine.ts <data.json> <hand dir> <extracted.json>...

import { readdirSync, existsSync } from "node:fs";
import { join } from "node:path";

const [output, handDir, ...extracted] = process.argv.slice(2);
if (!output || !handDir || extracted.length === 0) {
  console.error("usage: combine.ts <data.json> <hand dir> <extracted.json>...");
  process.exit(2);
}

const examples = (await Promise.all(extracted.map(path => Bun.file(path).json()))).flat();
const combined = await Promise.all(examples.map(async example => ({ ...example, hand: await handWritten(example.name) })));
await Bun.write(output, JSON.stringify(combined));
console.log(`${combined.length} examples, ${combined.filter(example => example.hand.length > 0).length} with hand-written Go`);

async function handWritten(name: string) {
  const directory = join(handDir, name);
  if (!existsSync(directory)) return [];
  const files = readdirSync(directory)
    .filter(file => file.endsWith(".go"))
    .sort((a, b) => Number(a !== "main.go") - Number(b !== "main.go") || a.localeCompare(b));
  return Promise.all(files.map(async file => ({ file, text: (await Bun.file(join(directory, file)).text()).trimEnd() })));
}
