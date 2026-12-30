// AI-generated JS, model GPT-6, reasoning effort unavailable.
// A checked-in bundle keeps the Nix/Haskell build entirely offline.
import {build} from "esbuild"
import {readFile, writeFile, readdir} from "node:fs/promises"
import {join} from "node:path"

const output = await build({
  entryPoints: ["src/index.ts"], outfile: "editor.js",
  bundle: true, minify: true, target: "es2022", format: "iife", metafile: true,
  banner: {js: "/* Generated from admin/src. Run npm run build. Third-party licenses in NOTICE.txt. */"}
})
const packages = new Set(Object.keys(output.metafile.inputs)
  .map(p => p.match(/^(node_modules\/(?:@[^/]+\/)?[^/]+)\//)?.[1]).filter(Boolean))
const notices = ["Third-party software included in the Studio editor\n"]
for (const dir of [...packages].sort()) {
  const pkg = JSON.parse(await readFile(join(dir, "package.json"), "utf8"))
  const file = (await readdir(dir)).find(s => /^licen[cs]e(\.(md|txt))?$/i.test(s))
  if (!file) throw new Error("License missing for " + pkg.name)
  notices.push(pkg.name + " " + pkg.version + "\n" + (await readFile(join(dir, file), "utf8")).trimEnd())
}
await writeFile("NOTICE.txt", notices.join("\n\n") + "\n")
