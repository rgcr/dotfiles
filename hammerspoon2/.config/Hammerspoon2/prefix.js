// Ctrl+. waits briefly for a second key. A menu-bar bolt replaces a popup.
module.exports.create = function () {
  const modal = hs.hotkey.createModal(["ctrl"], ".");
  let indicator;
  let timeout;

  modal.onEnter = () => {
    indicator = hs.menubar.create(false);
    indicator.title = "⚡";
    timeout = hs.timer.doAfter(1, () => modal.exit());
  };
  modal.onExit = () => {
    if (timeout) timeout.stop();
    if (indicator) indicator.destroy();
    timeout = indicator = null;
  };
  modal.bind([], "escape", () => modal.exit());

  return {
    bind(key, action) {
      modal.bind([], key, () => {
        // Leave the modal before changing apps so regular typing works again.
        modal.exit();
        action();
      });
    },
    destroy() {
      modal.exit();
      modal.destroy();
    },
  };
};
