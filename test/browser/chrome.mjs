// Headless Chrome for the browser peers: its launch and its teardown.
import { mkdtempSync, readFileSync, rmSync } from "node:fs";

// A detached Chrome leads its own process group. Chrome's crash dumps go to the
// user's own Crashpad folder unless --breakpad-dump-location names another.
// On Linux Chrome's WebGPU runs on Vulkan: without SwiftShader's Vulkan as its
// adapter, Chrome finds no shared image backing for a WebGPU swap chain and the
// canvas stays black.
const linuxGpu = process.platform === "linux"
  ? ["--enable-features=Vulkan,WebGPU", "--use-vulkan=swiftshader", "--use-webgpu-adapter=swiftshader"]
  : [];

// --password-store=basic keeps the profile's cookie key out of the desktop
// keyring: a locked GNOME Keyring holds every page load on a prompt no one
// answers. --disable-extensions keeps out the extensions a machine installs in
// every new profile, whose tabs take the foreground and leave the test's page
// hidden, where it draws no frames; --disable-background-networking keeps
// Chrome's own requests off the network. --no-sandbox lets Chrome start on a
// host that forbids the user namespace its sandbox needs, as Ubuntu does,
// which otherwise stops it, as src/lib/browser/chrome.f's SWITCHES say.
//
// Chrome's directory is new and directly in /tmp, named as chrome.f's DIR-NEW
// names it: Chrome's singleton socket is its TMPDIR plus 45 bytes
// (/org.chromium.Chromium.XXXXXX/SingletonSocket) and sun_path holds 108 (104
// on macOS), which a caller's nested TMPDIR passes, and Chrome then exits
// "Socket path too long". The directory is Chrome's profile, dump location and
// TMPDIR, so its temp entries go with it. Answers the child and the directory,
// which holds DevToolsActivePort; stopGroup removes it.
export function launch(chrome, log) {
  const dir = mkdtempSync(`/tmp/chrome-${process.pid}-`);
  try {
    const child = Bun.spawn([chrome, "--headless=new", "--no-sandbox", "--no-first-run", "--no-default-browser-check",
      "--password-store=basic", "--disable-extensions", "--disable-background-networking",
      "--enable-unsafe-webgpu", "--use-angle=swiftshader", "--disable-gpu-sandbox", ...linuxGpu,
      "--disable-updater-scheduler", `--breakpad-dump-location=${dir}`, "--remote-debugging-port=0",
      `--user-data-dir=${dir}`, "about:blank"],
      { detached: true, env: { ...process.env, TMPDIR: dir }, stdout: "ignore", stderr: Bun.file(log) });
    return { child, dir };
  } catch (error) {
    rmSync(dir, { recursive: true });
    throw error;
  }
}

// Ends launch's Chrome, then removes its directory, which nothing of Chrome's
// writes to once its process group is gone.
export async function stopGroup({ child, dir }, socket) {
  await endGroup(child, socket);
  rmSync(dir, { recursive: true });
}

// Chrome removes its code-sign clone only when the browser closes itself; what
// is left of its group after that runs nothing a test checks.
async function endGroup(child, socket) {
  const group = child.pid;
  let signals = ["SIGTERM", "SIGKILL"];
  if (socket?.readyState === WebSocket.OPEN) {
    socket.send(JSON.stringify({ id: 0, method: "Browser.close" }));
    await child.exited;
    signals = ["SIGKILL"];
  }
  for (const signal of signals) {
    if (!signalGroup(group, signal)) return;
    // A ceiling: a starved host takes seconds to end Chrome's processes.
    const limit = performance.now() + 60_000;
    while (performance.now() < limit) {
      if (!signalGroup(group, 0)) return;
      await Bun.sleep(25);
    }
  }
  throw new Error(`Chrome process group ${group} survived SIGKILL`);
}

// Whether a member is left. Darwin answers EPERM, not ESRCH, while the group's
// last members have exited but are not yet reaped: members remain.
function signalGroup(group, signal) {
  try { process.kill(-group, signal); return true; }
  catch (error) { if (error.code === "ESRCH") return false; if (error.code === "EPERM") return true; throw error; }
}

export async function until(check) {
  const limit = performance.now() + 15000;
  while (performance.now() < limit) { if (await check()) return; await Bun.sleep(25); }
  throw new Error("browser condition timed out");
}

// Chrome creates DevToolsActivePort before it writes the port into it, so the
// port is taken only from a whole first line. child and log are the child
// launch answered and the log it was given.
export async function devtoolsPort(child, active, log) {
  let port;
  await until(() => {
    try { port = /^(\d+)\n/.exec(readFileSync(active, "utf8"))?.[1]; }
    catch (error) { if (error.code !== "ENOENT") throw error; }
    if (port !== undefined) return true;
    if (child.exitCode === null && child.signalCode === null) return false;
    const ending = child.signalCode === null ? `code ${child.exitCode}` : `signal ${child.signalCode}`;
    const tail = readFileSync(log, "utf8").trimEnd().split("\n").slice(-20).join("\n");
    throw new Error(`Chrome exited with ${ending} before it wrote ${active}; the last lines of ${log}:\n${tail}`);
  });
  return port;
}
