// Native alternative, disabled. The active shortcut runs spacesctl in init.js.
// To restore this version, uncomment it and bind arrange.run(desktopApps, alert).
/*
// Arrange normal app windows using Hammerspoon's native desktop API.
// The caller supplies desktop assignments and the result notification.
let arranging = false;
module.exports.run = async function (desktopApps, notify) {
  if (arranging) return;
  arranging = true;
  try {
    if (!hs.screen.spacesAvailable()) throw new Error("Desktop controls are unavailable");
    const desktops = new Map(hs.screen.allSpaces()
      .filter(space => space.type === "desktop")
      .map(space => [space.desktopNumber, space]));
    const targets = new Map();
    // Validate the whole layout before moving anything.
    for (const [number, bundleIDs] of Object.entries(desktopApps)) {
      const desktop = desktops.get(Number(number));
      if (!desktop) throw new Error(`Desktop ${number} does not exist`);
      for (const bundleID of bundleIDs) {
        if (targets.has(bundleID)) throw new Error(`${bundleID} is assigned twice`);
        targets.set(bundleID, desktop);
      }
    }

    let moved = 0, placed = 0, skipped = 0, failed = 0;
    // Enumerate all processes: Firefox can have several with the same bundle ID.
    for (const app of hs.application.runningApplications()) {
      const target = targets.get(app.bundleID);
      if (!target) continue;
      for (const window of app.allWindows) {
        try {
          const spaces = window.spaces;
          // Ignore helper panels, fullscreen windows and windows on every desktop.
          if (!window.isStandard || window.isFullscreen || spaces.length !== 1 || spaces[0].type !== "desktop") {
            skipped++;
            continue;
          }
          if (spaces[0].id === target.id) { placed++; continue; }
          // The native Promise resolves only after macOS confirms the move.
          await window.moveToSpace(target);
          moved++;
        } catch (error) {
          failed++;
          console.error(`${app.name} · window ${window.id} → Desktop ${target.desktopNumber}: ${error.message || error}`);
        }
      }
    }
    const summary = `${moved} moved · ${placed} already placed · ${skipped} skipped · ${failed} failed`;
    console.log("Arrange: " + summary);
    notify(summary + (failed ? " — see Console" : ""));
  } catch (error) {
    console.error(error.message || error);
    notify("Arrange: " + (error.message || error));
  } finally {
    arranging = false;
  }
};

// Example assignments for init.js when restoring the native implementation:
const desktopApps = {
  1: ["dev.herdr.app", "com.googlecode.iterm2"],
  2: ["com.google.Chrome", "org.mozilla.firefox", "com.microsoft.edgemac"],
  3: ["com.microsoft.Outlook"],
  4: ["com.microsoft.teams2"],
  5: ["com.microsoft.onenote.mac"],
};
// const arrange = require("./arrange.js");
// prefix.bind("r", () => arrange.run(desktopApps, alert));
*/
