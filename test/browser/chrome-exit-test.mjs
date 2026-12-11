// devtoolsPort on a Chrome that exits before it writes its port, played by a
// shell script. `bun test/browser/chrome-exit-test.mjs` runs it; exit 0 passes.
import assert from "node:assert/strict";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { devtoolsPort, launch } from "../../src/lib/browser/chrome.mjs";

const LINE = "FATAL:platform_channel.cc Socket path too long";
const dir = mkdtempSync(join(tmpdir(), "habu-chrome-exit-"));
let headless;
try {
  const chrome = join(dir, "chrome");
  writeFileSync(chrome, `#!/bin/sh\necho '${LINE}' >&2\nexit 3\n`, { mode: 0o755 });
  const log = join(dir, "chrome.log");
  headless = launch(chrome, log);
  const start = performance.now();
  await assert.rejects(devtoolsPort(headless.child, join(headless.dir, "DevToolsActivePort"), log), (error) => {
    assert.match(error.message, /exited with code 3 /);
    assert.ok(error.message.includes(LINE), error.message);
    return true;
  });
  const took = performance.now() - start;
  assert.ok(took < 2000, `devtoolsPort took ${took} ms`);
  console.log(`chrome exit: rejected in ${Math.round(took)} ms`);
} finally {
  if (headless) rmSync(headless.dir, { recursive: true, force: true });
  rmSync(dir, { recursive: true, force: true });
}
