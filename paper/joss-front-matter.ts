// Quarto rewrites the YAML header of paper.md (dates in ISO format, extra
// fields). JOSS needs the header as written, so copy it from paper.qmd.
const header = (text: string): string => {
  const m = text.match(/^---\r?\n[\s\S]*?\r?\n---\r?\n/);
  if (!m) throw new Error("No YAML header found");
  return m[0];
};

const md = "paper.md";
try {
  Deno.statSync(md);
} catch {
  Deno.exit(0); // paper.md was not rendered this time
}
const qmd = Deno.readTextFileSync("paper.qmd");
const out = Deno.readTextFileSync(md);
Deno.writeTextFileSync(md, header(qmd) + out.slice(header(out).length));
