// Checks how the Go lines of dist/data.json are paired with PureScript lines, so that mapping
// mistakes show up here instead of in screenshots.
//
//   bun scripts/audit-mapping.ts [data.json]
//
// Rules:
//   opener       A block opener (`if … {`, `} else {`, `case …:`, `for … {`) whose whole body maps
//                to one PureScript line other than the opener's. A branch should name its own
//                guard, pattern or `else`. A body that starts on the line right after an opener
//                ending in `do`, `->` or `=` is fine.
//   unmapped-go  A Go line with code but no PureScript line.
//
// A finding the mapping can't do better on is listed in `exceptions` with its reason. An
// exception that matches nothing any more is reported too, so the list can't go stale.
// Exits with 1 when anything is reported.

type Example = { name: string; purs: string; go: string; map: (number | null)[] };
type Finding = { example: string; rule: string; goLine: number; text: string; note: string };
type Exception = { example: string; rule: string; go: RegExp; reason: string };

const exceptions: Exception[] = [
  {
    example: "InPlace",
    rule: "opener",
    go: /^for _, n := range numbers \{$/,
    reason: "the loop of an inlined foldl stays on the call; its body goes to the lambda",
  },
  {
    example: "Closures",
    rule: "opener",
    go: /^(for _, rule := range \[\]shared\.Rule\{\{Name: "positive"|\}\}, \{Name: "(small|even)"|\}\}\} \{$)/,
    reason:
      "the array of records written in `rules` is spread over the lines of the for_ that loops over it; each function literal's body goes to its lambda",
  },
  {
    example: "Routes",
    rule: "opener",
    go: /^(Ex_Routes_ffi\.Serve\(Ex_Routes_ffi\.Route\{|\}, Done: func)/,
    reason: "a record of callbacks stays on the call that passes it; each callback's body goes to its lambda",
  },
  {
    example: "Sink",
    rule: "opener",
    go: /^(if i < 1 \{|\} else if i > 100 \{)$/,
    reason: "the branch is the `problem` of a let on another line, inlined; the `if` is the guard's own line",
  },
  {
    example: "Poly",
    rule: "opener",
    go: /^(if|\} else if) prim\.CompareString\(x, "w[24]"\) [<>] 0 \{$/,
    reason: "the branch returns `low` or `high`, which the call on line 19 passes in",
  },
  {
    example: "Apply",
    rule: "opener",
    go: /^if prim\.IntMod\(i, 3\) == 0 \{$/,
    reason:
      "the append of a fused pipeline stays on the pipeline's first line; the mapped value carries a span to its `map` stage",
  },
  {
    example: "NQueens",
    rule: "opener",
    go: /^if accumulator \{$/,
    reason:
      "the filter's test is the inlined `safeFrom`; the append of the fused concatMap, filter and map stays on the concatMap's line",
  },
  {
    example: "Fusion",
    rule: "opener",
    go: /^if value > 5 \{$/,
    reason: "the section `(_ > 5)` that the filter runs has no position of its own, so the `if` stays on the pipeline",
  },
  {
    example: "Arrays",
    rule: "opener",
    go: /^if 1 < int32\(len\(more\)\) \{$/,
    reason: "case of `more !! 1`: the bounds test is the index itself, on the case's line",
  },
  {
    example: "MaybeEither",
    rule: "opener",
    go: /^(case 0:|default:)$/,
    reason: "case of `safeDiv 10 n`: the switch tests safeDiv's own clauses, the bodies are the outer alternatives",
  },
  {
    example: "MaybeEither",
    rule: "opener",
    go: /^if found != maybe\.NoInt \{$/,
    reason: "case of `firstEven …`: the test is `find`'s own pattern, in Data.Array, so it stays on the case",
  },
  {
    example: "MaybeInt",
    rule: "opener",
    go: /^if found != maybe\.NoInt \{$/,
    reason: "case of `firstEven …`: the test is `find`'s own pattern, in Data.Array, so it stays on the code around it",
  },
  {
    example: "Poly2",
    rule: "opener",
    go: /^if (4 [<=]=? y|prim\.CompareString\("w9", y\) < 0|"w9" == y) \{$/,
    reason: "case of `compare x y`: the comparison is `compare`'s own, so it stays on the case",
  },
  {
    example: "RBTree",
    rule: "opener",
    go: /^if newKey (<|==) key2? \{$/,
    reason: "case of `compare newKey key`: the comparison is `compare`'s own, so it stays on the case",
  },
  {
    example: "CFold",
    rule: "opener",
    go: /^if depth == 0 \{$/,
    reason: "the guard `isBottom depth` picks `leaf number`, an inlined helper; its body goes to the helper",
  },
  {
    example: "Classes",
    rule: "unmapped-go",
    go: /^(type Card struct \{|Rank int32|Suit Suit)$/,
    reason: "a record struct is named after its synonym once all Go is written, when the synonym's line is no longer known",
  },
  {
    example: "Classes",
    rule: "unmapped-go",
    go: /^(func eqCardConsIntConsSuitNil|scrutinee2? := eqCardConsIntConsSuitNilGet2|tail := scrutinee ==|return eqCardConsIntConsSuitNilGet|func eqCardConsIntConsSuitNilGet2?\(card Card\)|return card\.(Rank|Suit)$)/,
    reason: "Eq for a record is built from Data.Eq's instances for its fields; no line of the example writes it",
  },
];

const path = process.argv[2] ?? `${import.meta.dir}/../dist/data.json`;
const data = await Bun.file(path).json();
const examples: Example[] = Array.isArray(data) ? data : data.examples;

const findings: Finding[] = examples.flatMap(example => [...openers(example), ...unmapped(example)]);
const used = new Set<Exception>();
const reported = findings.filter(finding => {
  const exception = exceptions.find(
    exception =>
      exception.example === finding.example && exception.rule === finding.rule && exception.go.test(finding.text),
  );
  if (exception) used.add(exception);
  return !exception;
});
const stale = exceptions.filter(exception => !used.has(exception));

for (const [example, group] of Map.groupBy(reported, finding => finding.example)) {
  console.log(example);
  for (const finding of group)
    console.log(`  [${finding.rule}] go ${finding.goLine}  ${finding.text.slice(0, 60)}   ${finding.note}`);
}
for (const exception of stale) console.log(`stale exception: ${exception.example} ${exception.rule} ${exception.go}`);
console.log(`\n${reported.length} findings, ${findings.length - reported.length} excepted, ${stale.length} stale exceptions`);
process.exit(reported.length + stale.length > 0 ? 1 : 0);

function openers(example: Example): Finding[] {
  const { go, ps } = lines(example);
  return go.flatMap((line, index) => {
    const text = line.trim();
    if (!isOpener(text)) return [];
    const opener = example.map[index];
    const body = bodyLines(go, index).map(at => example.map[at]);
    const origins = [...new Set(body.filter(origin => origin != null))];
    if (opener == null || origins.length !== 1 || origins[0] === opener) return [];
    const origin = origins[0]!;
    if (opensBlockOnNextLine(ps, opener, origin)) return [];
    const note = `→ ${opener}, body all → ${origin}: ${ps[origin - 1]?.trim().slice(0, 40)}`;
    return [{ example: example.name, rule: "opener", goLine: index + 1, text, note }];
  });
}

function unmapped(example: Example): Finding[] {
  const { go } = lines(example);
  let inImports = false;
  return go.flatMap((line, index) => {
    const text = line.trim();
    if (text === "import (") inImports = true;
    else if (inImports && text === ")") inImports = false;
    if (inImports || example.map[index] != null || !hasCode(text)) return [];
    return [{ example: example.name, rule: "unmapped-go", goLine: index + 1, text, note: "" }];
  });
}

function lines(example: Example) {
  return { go: example.go.split("\n"), ps: example.purs.split("\n") };
}

function isOpener(text: string) {
  if (/^(case .*|default.*):(\s*\/\/.*)?$/.test(text)) return true;
  return text.endsWith("{") && !/^(func |type |import)/.test(text);
}

// The lines one level inside the opener at `index`.
function bodyLines(go: string[], index: number) {
  const depth = indentation(go[index]);
  const body: number[] = [];
  for (let at = index + 1; at < go.length && (go[at].trim() === "" || indentation(go[at]) > depth); at++)
    if (go[at].trim() !== "" && indentation(go[at]) === depth + 1) body.push(at);
  return body;
}

function opensBlockOnNextLine(ps: string[], opener: number, origin: number) {
  const nextLine = ps.findIndex((line, at) => at >= opener && line.trim() !== "") + 1;
  return origin === nextLine && /(\bdo|->|=)$/.test(ps[opener - 1].trim());
}

function hasCode(text: string) {
  return text !== "" && !/^(package |import |\(|\)|"|\/\/|\})/.test(text);
}

function indentation(line: string) {
  return line.match(/^\t*/)![0].length;
}
