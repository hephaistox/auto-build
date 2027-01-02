// Formats the shell scripts given, in place (auto-build.code.web).
import { readFileSync, writeFileSync } from "node:fs";
import { format } from "@wasm-fmt/shfmt";

for (const file of process.argv.slice(2)) {
  const source = readFileSync(file, "utf8");
  const formatted = format(source, file, {
    indent: 2,
    binaryNextLine: true,
    switchCaseIndent: true,
    spaceRedirects: true,
  });
  if (formatted !== source) writeFileSync(file, formatted);
}
