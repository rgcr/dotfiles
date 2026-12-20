// Hammerspoon 2 config. Keep the same shortcuts as the Lua setup.

// ── Startup ──────────────────────────────────────────────────

hs.ipc.start();
if (!hs.permissions.checkAccessibility()) hs.permissions.requestAccessibility();
// Carry the shortcut's confirmation across reloads, but not app restarts.
const confirmReload = hs.userdefaults.get("reloadShortcutPID") === hs.appinfo.pid;
hs.userdefaults.clear("reloadShortcutPID");

// ── Keys and apps ─────────────────────────────────────────────

// Hyper = Cmd + Ctrl + Option. Ctrl+. opens the one-second app prefix.
const hyper = ["cmd", "ctrl", "alt"];
const prefix = require("./prefix.js").create();
const alert = message => hs.ui.alert(message).duration(2).show();
// Hammerspoon 2 matches exact running app names (iTerm2, not iTerm).
const apps = {
  return: "iTerm2", "/": "iTerm2", ",": "Herdr", h: "Herdr",
  f: "Firefox", e: "Microsoft Edge", x: "Microsoft Excel",
  m: "Microsoft Outlook", o: "Obsidian", n: "Microsoft OneNote",
  t: "Microsoft Teams", c: "Google Chrome", v: "Code",
};

// ── Focus helpers ─────────────────────────────────────────────

// Focus running apps without launching additional ones.
function focusApp(name) {
  const app = hs.application.matchingName(name);
  if (!app?.isRunning) return;
  // Multiple processes can share an app name and bundle ID (e.g. Firefox).
  // Prefer the most recently used window over the first matching process.
  const window = windows.windows("focusedLast").find(window =>
    app.bundleID ? window.application?.bundleID === app.bundleID : window.pid === app.pid
  );
  if (window) focusWindow(window);
  else app.activate(false);
}

function focusWindow(window) {
  // Resolve the ID again: a window may close while the picker is open.
  const current = window && hs.window.forID(window.id);
  if (!current || current.pid !== window.pid) {
    alert("That window has closed");
    return;
  }
  current.application?.unhide();
  current.application?.activate(false);
  if (current.isMinimized) current.unminimize();
  current.raise();
  current.focus();
}

// ── App shortcuts · Hyper+key or Ctrl+. → key ──────────────────

for (const [key, name] of Object.entries(apps)) {
  hs.hotkey.bind(hyper, key, () => focusApp(name));
  prefix.bind(key, () => focusApp(name));
}

// ── System and window shortcuts ───────────────────────────────

// Hyper+R reloads this config; Hyper+L locks the screen.
hs.hotkey.bind(hyper, "r", () => {
  hs.userdefaults.set("reloadShortcutPID", hs.appinfo.pid);
  hs.reload();
});
hs.hotkey.bind(hyper, "l", () => hs.power.lockScreen());

// Cmd+Q closes a window; Cmd+Shift+Q quits the app.
hs.hotkey.bind(["cmd", "shift"], "q", () => hs.application.frontmost()?.kill());
hs.hotkey.bind(["cmd"], "q", () => hs.window.focusedWindow()?.close());

// Hyper+Left/Right moves the focused window between monitors.
for (const [key, direction] of [["left", "previous"], ["right", "next"]]) {
  hs.hotkey.bind(hyper, key, () => {
    const window = hs.window.focusedWindow();
    if (window?.screen) window.moveToScreen(window.screen[direction]());
  });
}

// ── Move focused window · Cmd+Shift+1–9 ────────────────────────

// macOS screenshot shortcuts must use Hyper+3/4/5; see README.
// Send the window to an existing desktop without following it.
async function moveWindowToDesktop(number) {
  const window = hs.window.focusedWindow();
  if (!window?.isStandard) { alert("Focus a normal app window first"); return; }
  const desktop = hs.screen.allSpaces().find(space =>
    space.type === "desktop" && space.desktopNumber === number
  );
  if (!desktop) { alert(`Desktop ${number} does not exist`); return; }
  try {
    // Native moving rejects fullscreen and all-desktop windows.
    await window.moveToSpace(desktop);
    alert(`Moved to Desktop ${number}`);
  } catch (error) {
    console.error(error.message || error);
    alert("Could not move window — see Console");
  }
}
for (let number = 1; number <= 9; number++) {
  hs.hotkey.bind(["cmd", "shift"], String(number), () => moveWindowToDesktop(number));
}

// ── Arrange desktops · Ctrl+. → r ─────────────────────────────

// Share the CLI layout at ~/.config/spacesctl/config.toml.
// The commented native alternative is preserved in arrange.js.
let arranging = false;
prefix.bind("r", async () => {
  if (arranging) return;
  arranging = true;
  try {
    const result = await hs.task.runAsync(hs.fs.pathToAbsolute("~/.local/bin/spacesctl"), ["arrange"]);
    if (result.stdout.trim()) console.log(result.stdout.trim());
    alert("Windows arranged");
  } catch (error) {
    console.error(error.stderr || error.message || error);
    alert("Arrange failed — see Console");
  } finally {
    arranging = false;
  }
});

// ── Window history · Ctrl+. → . ────────────────────────────────

// Track standard windows across all desktops, excluding our own UI.
const windows = hs.windowfilter.create({
  default: {},
  override: { allowRoles: "AXStandardWindow" },
  apps: { [hs.appinfo.bundleIdentifier]: false, "org.hammerspoon.Hammerspoon": false },
});
windows.on("windowFocused", () => {});

// Toggle between the current and most recently focused window.
prefix.bind(".", () => {
  const currentID = hs.window.focusedWindow()?.id;
  const previous = windows.windows("focusedLast").find(window => window.id !== currentID);
  if (previous) focusWindow(previous);
});

// ── Window search · Ctrl+. → Space or Hyper+Space ──────────────

const picker = require("./window_picker.js").create(choice => {
  hs.timer.doAfter(0.1, () => focusWindow(choice.window));
});

function showWindowSearch() {
  if (picker.visible) { picker.hide(true); return; }
  const activeSpaces = new Set(hs.screen.all().map(screen => screen.currentSpace?.id));
  // Current-desktop windows come first; preserve focus order within each group.
  const current = [];
  const others = [];
  const icons = new Map();
  for (const window of windows.windows("focusedLast")) {
    try {
      const app = window.application;
      if (!app?.bundleID || !app.name || window.id <= 0 || !window.spaces.length) continue;
      if (!icons.has(app.bundleID)) {
        const image = HSImage.fromAppBundle(app.bundleID, "");
        if (image) image.size = new HSSize(32, 32);
        icons.set(app.bundleID, image?.toDataURL("png"));
      }
      const icon = icons.get(app.bundleID);
      if (!icon) continue;
      const choice = {
        text: app.name, subText: window.title || "", icon,
        windowID: window.id, window,
        currentDesktop: window.isVisible && window.spaces.some(space => activeSpaces.has(space.id)),
      };
      (choice.currentDesktop ? current : others).push(choice);
    } catch (error) {
      console.debug("Skipping unavailable window: " + error.message);
    }
  }
  picker.show([...current, ...others]);
}

prefix.bind("space", showWindowSearch);
hs.hotkey.bind(hyper, "space", showWindowSearch);

hs.application.on("didActivate", app => {
  if (app.pid !== hs.appinfo.pid && picker.visible) picker.hide(false);
});

// ── Menu bar · Current desktop ────────────────────────────────

const spaceIndicator = hs.menubar.create(false);
spaceIndicator.setTooltip("Current desktop");
function updateSpaceIndicator() {
  const number = hs.screen.focusedSpace()?.desktopNumber;
  spaceIndicator.title = number ? `[${number}]` : "[?]";
}
updateSpaceIndicator();
hs.screen.on("spaceChange", updateSpaceIndicator);
hs.screen.on("change", updateSpaceIndicator);

// ── Cleanup on reload or quit ─────────────────────────────────

hs.onShutdown = () => {
  picker.destroy();
  prefix.destroy();
};

console.log("Hammerspoon 2 shortcuts loaded");
if (confirmReload) alert("Hammerspoon config reloaded");
