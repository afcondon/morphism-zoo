// Extract the code the Zoo displays from the code the compiler checked.
//
//   node tools/snippets.mjs [out]      (default: src/Zoo/Generated/Snippets.purs)
//
// Every region of src/Zoo/**/*.purs between
//
//   -- snippet:begin NAME
//   -- snippet:end NAME
//
// becomes one field of the record `snippets` in the generated module, named
// NAME in camelCase. A field holds the region's text (`code`, dedented) and
// its declarations: each `name :: type` signature with the `-- |` comment
// above it. Nothing in the UI types code by hand; it reads these fields, and
// a misspelt snippet name is a compile error. `make check-snippets` runs this
// to a temporary file and fails if it differs from the committed module.
import { readFileSync, readdirSync, statSync, writeFileSync, mkdirSync } from "node:fs";
import { dirname, join, relative } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const repo = join(here, "..");
const sourceRoot = join(repo, "src", "Zoo");
const generatedDirectory = join(sourceRoot, "Generated");
const out = process.argv[2] || join(generatedDirectory, "Snippets.purs");

const sources = (directory) =>
  readdirSync(directory).flatMap((entry) => {
    const path = join(directory, entry);
    if (path === generatedDirectory) return [];
    if (statSync(path).isDirectory()) return sources(path);
    return path.endsWith(".purs") ? [path] : [];
  }).sort();

const camel = (name) => name.replace(/-([a-z0-9])/g, (_, c) => c.toUpperCase());

const dedent = (lines) => {
  const indents = lines.filter((l) => l.trim() !== "").map((l) => l.match(/^ */)[0].length);
  const cut = indents.length ? Math.min(...indents) : 0;
  return lines.map((l) => l.slice(cut));
};

const trimBlank = (lines) => {
  let start = 0, end = lines.length;
  while (start < end && lines[start].trim() === "") start++;
  while (end > start && lines[end - 1].trim() === "") end--;
  return lines.slice(start, end);
};

// Declarations: `name :: type` (continuing on indented lines), with the
// `-- |` doc comment immediately above.
const declarations = (lines) => {
  const found = [];
  let documentation = [];
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    const doc = line.match(/^-- \|\s?(.*)$/);
    if (doc) { documentation.push(doc[1]); continue; }
    const signature = line.match(/^([a-z][A-Za-z0-9_']*)\s*::\s*(.*)$/);
    if (signature) {
      let type = signature[2];
      while (i + 1 < lines.length && /^\s+\S/.test(lines[i + 1])) type += " " + lines[++i].trim();
      const name = signature[1];
      let body = "";
      for (let j = i + 1; j < lines.length; j++) {
        const definition = lines[j].match(new RegExp("^" + name + "\\s*=\\s*(.*)$"));
        if (definition) { body = definition[1].trim(); break; }
        if (/^[a-z]/.test(lines[j]) && !lines[j].startsWith(name)) break;
      }
      found.push({ name, signature: type.replace(/\s+/g, " ").trim(), documentation: documentation.join(" ").trim(), body });
    }
    if (!/^\s/.test(line)) documentation = [];
  }
  return found;
};

const snippets = new Map();
for (const file of sources(sourceRoot)) {
  const lines = readFileSync(file, "utf8").split("\n");
  let open = null;
  lines.forEach((line, index) => {
    const begin = line.match(/^\s*-- snippet:begin ([a-z0-9-]+)\s*$/);
    const end = line.match(/^\s*-- snippet:end ([a-z0-9-]+)\s*$/);
    const where = `${relative(repo, file)}:${index + 1}`;
    if (begin) {
      if (open) throw new Error(`${where}: snippet ${begin[1]} begins inside ${open.name}`);
      if (snippets.has(begin[1])) throw new Error(`${where}: snippet ${begin[1]} defined twice`);
      open = { name: begin[1], lines: [], file: relative(repo, file) };
    } else if (end) {
      if (!open || open.name !== end[1]) throw new Error(`${where}: snippet:end ${end[1]} does not close ${open ? open.name : "anything"}`);
      const body = trimBlank(dedent(open.lines));
      snippets.set(open.name, { file: open.file, code: body.join("\n"), declarations: declarations(body) });
      open = null;
    } else if (open) {
      open.lines.push(line);
    }
  });
  if (open) throw new Error(`${relative(repo, file)}: snippet ${open.name} never ends`);
}

const literal = (text) =>
  '"' + text.replace(/\\/g, "\\\\").replace(/"/g, '\\"').replace(/\n/g, "\\n").replace(/\t/g, "\\t") + '"';

const names = [...snippets.keys()].sort();
const field = (name) => {
  const { file, code, declarations: found } = snippets.get(name);
  const declared = found.map((d) =>
    `{ name: ${literal(d.name)}, signature: ${literal(d.signature)}, documentation: ${literal(d.documentation)}, body: ${literal(d.body)} }`);
  return [
    `  , ${camel(name)}:`,
    `      { name: ${literal(name)}`,
    `      , source: ${literal(file)}`,
    `      , code: ${literal(code)}`,
    `      , declarations: [${declared.length ? " " + declared.join("\n          , ") + " " : ""}]`,
    `      }`,
  ].join("\n");
};

const recordType = names.map((name) => `${camel(name)} :: Snippet`).join("\n  , ");
const body = names.map(field).join("\n").replace(/^  , /, "  { ");

const module = `-- | GENERATED by tools/snippets.mjs from the snippet markers in src/Zoo.
-- | Do not edit: run \`make snippets\`. \`make check-snippets\` fails if this
-- | file is not what the generator would write.
module Zoo.Generated.Snippets
  ( Snippet
  , Declaration
  , snippets
  ) where

type Declaration = { name :: String, signature :: String, documentation :: String, body :: String }

type Snippet =
  { name :: String
  , source :: String
  , code :: String
  , declarations :: Array Declaration
  }

snippets ::
  { ${recordType}
  }
snippets =
${body}
  }
`;

mkdirSync(dirname(out), { recursive: true });
writeFileSync(out, module);
console.log(`${names.length} snippets -> ${relative(repo, out)}`);
