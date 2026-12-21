import { View, div } from "gpui-kit";
import { v_flex, h_flex } from "gpui-base";
import { exec, theme, props, closeOverlay, checking } from "herdr";

const timestamp = value => {
  const d = new Date(value);
  const now = new Date();
  const yesterday = new Date();
  yesterday.setDate(now.getDate() - 1);
  const day = d.toDateString() === now.toDateString() ? "Today"
    : d.toDateString() === yesterday.toDateString() ? "Yesterday"
    : ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"][d.getMonth()]
      + " " + d.getDate() + (d.getFullYear() === now.getFullYear() ? "" : ", " + d.getFullYear());
  return day + " at " + String(d.getHours()).padStart(2, "0") + ":" + String(d.getMinutes()).padStart(2, "0");
};

export default class SavedSessions extends View {
  init(_props, cx) {
    this.busy = false;
    this.saved = null;
    this.snapshots = [];
    this.selecting = false;
    this.preview = null;
    this.report = null;
    this.applied = false;
    this.showDetails = false;
    this.activity = "";
    this.error = "";
    if (!checking()) this.perform("status", cx);
  }

  perform(action, cx) {
    if (this.busy) return;
    this.busy = true;
    this.error = "";
    this.activity = action === "apply" ? "Restoring…" : "Checking…";
    this.preview = null;
    this.applied = false;
    cx.notify();
    cx.spawn(async cx => {
      let previewNext = false;
      try {
        const args = action === "apply" ? ["restore", "--apply"] : [action];
        if ((action === "restore" || action === "apply") && this.saved?.id)
          args.push("--snapshot", this.saved.id);
        const result = await exec("hctl", ["session", ...args], { timeout: 180000 });
        const data = JSON.parse(result.stdout);
        if (result.code !== 0 || data.error) throw new Error(data.error || result.stderr);
        if (action === "status") {
          this.snapshots = data.snapshots || [];
          this.saved = this.snapshots[0] || (data.saved_at ? data : null);
          this.selecting = false;
          this.report = null;
          previewNext = Boolean(this.saved?.id);
        } else {
          this.report = data;
          this.preview = action === "restore" ? data : null;
          this.applied = action === "apply";
        }
      } catch (error) {
        this.error = String(error).replace(/^Error: /, "");
        this.report = null;
      }
      this.busy = false;
      cx.notify();
      if (previewNext) this.perform("restore", cx);
    });
  }

  render() {
    const t = theme();
    const saved = this.saved;
    const missingRefs = new Set((saved?.unresolved || []).map(row => row.terminal));
    const actions = this.report?.actions || [];
    const pendingRows = actions.filter(a => a.action === "resume" || a.action === "shell");
    const pending = pendingRows.length;
    const running = actions.filter(a => a.action === "keep-live").length;
    const skipped = actions.filter(a => a.action === "skip").length;
    const waiting = actions.filter(a => a.action === "wait").length;
    const canRestore = Boolean(this.preview && (pending || this.preview.layout_changed));
    const details = actions.filter(a => a.action === "skip" || a.action === "wait" || a.warning || missingRefs.has(a.terminal))
      .map(row => ({ ...row, detail: row.warning || row.reason || "Conversation ID wasn’t saved." }));
    for (const row of [...(saved?.unresolved || []), ...(saved?.skipped || [])]) {
      if (!details.some(item => item.terminal === row.terminal))
        details.push({ ...row, detail: row.reason || "Not included in this snapshot." });
    }
    const warnings = [...new Set([...(saved?.warnings || []), ...(this.report?.warnings || [])])];
    const detailCount = details.length + warnings.length;
    const headline = this.busy ? this.activity : this.error ? (this.activity === "Restoring…" ? "Restore failed" : "Couldn’t check this session")
      : !saved ? "No saved session yet"
      : !this.report ? "Ready to check"
      : this.applied ? (pending ? pending + (pending === 1 ? " pane restored" : " panes restored")
        : this.report.layout_changed ? "Layout restored" : "Nothing restored")
      : pending ? pending + (pending === 1 ? " pane to restore" : " panes to restore")
      : this.preview?.layout_changed ? "Layout ready to restore"
      : waiting ? "Waiting for Herdr recovery"
      : running && !skipped ? "Everything is open" : "Nothing to restore";
    const done = !this.busy && !this.error && Boolean(this.report) && (this.applied || !canRestore);
    const groupedRows = (rows, withDetails = false) => {
      const groups = new Map();
      for (const row of rows) {
        const key = row.space || row.space_name || "Other panes";
        if (!groups.has(key)) groups.set(key, { name: row.space_name || "Other panes", rows: [] });
        groups.get(key).rows.push(row);
      }
      return [...groups.values()].map(group => v_flex().p(10).gap(8).rounded(7).bg(t.raised)
        .child(div().text_size(12).font_semibold().child(group.name))
        .children(group.rows.map(row => v_flex().ml(4).pl(12).py(2).border_l(2).border_color(t.border).gap(4)
          .child(h_flex().gap(8).items_center()
            .child(div().flex_1().truncate().tooltip(row.location || row.label || row.terminal)
              .child(row.label || row.terminal))
            .when(row.action === "shell", el => el.child(div().text_size(10).text_color(t.muted).child("Shell only"))))
          .when(withDetails, el => el.child(div().text_size(11).text_color(t.muted).child(row.detail))))));
    };
    const button = (label, action, primary = false, enabled = true) => div().px(12).py(8).rounded(6).text_size(12)
      .when(primary, el => el.bg(enabled && !this.busy ? t.accent : t.raised))
      .text_color(this.busy || !enabled ? t.dim : primary ? t.accent_foreground : t.foreground)
      .when(enabled && !this.busy, el => el.cursor_pointer().when(!primary, el => el.hover(el => el.bg(t.hover))))
      .on_click((_e, cx) => { if (enabled) this.perform(action, cx); }).child(label);

    return v_flex().p(20).gap(16).bg(t.popover).text_color(t.foreground).text_size(13)
      .child(h_flex().items_center()
        .child(div().flex_1().font_semibold().text_size(14).child("Restore sessions"))
        .child(div().px(7).py(4).rounded(5).text_size(12).cursor_pointer().text_color(t.muted)
          .hover(el => el.bg(t.hover)).on_click(() => closeOverlay(props().overlay)).child("Close")))
      .child(v_flex().gap(6).py(4)
        .child(div().font_semibold().text_size(19).child(headline))
        .when(running > 0 && !this.busy, el => el.child(div().text_color(t.muted).child(running + " panes already open")))
        .when(!saved && !this.busy && !this.error, el => el.child(div().text_color(t.muted).child("Use Save in the sidebar to create one."))))
      .when(Boolean(this.error), el => el.child(div().text_color(t.blocked).child(this.error)))
      .when(Boolean(saved), el => el.child(h_flex().items_center().gap(8).py(6).rounded(5).text_size(12)
        .when(this.snapshots.length > 1 && !this.busy, el => el.cursor_pointer().hover(el => el.bg(t.hover)))
        .on_click((_e, cx) => {
          if (!this.busy && this.snapshots.length > 1) { this.selecting = !this.selecting; cx.notify(); }
        })
        .child(div().flex_1().text_color(t.muted)
          .child("Saved " + timestamp(saved.saved_at)))
        .when(this.snapshots.length > 1, el => el.child(div().text_color(t.muted).child(this.selecting ? "Hide ▴" : "Change ▾")))))
      .when(this.selecting, el => el.child(v_flex().gap(4).children(this.snapshots.map((s, index) =>
        div().px(10).py(7).rounded(5).bg(s.id === saved?.id ? t.selected : t.raised).cursor_pointer()
          .on_click((_e, cx) => {
            if (this.busy) return;
            this.saved = s; this.report = null; this.selecting = false; this.showDetails = false;
            this.perform("restore", cx);
          }).child(timestamp(s.saved_at) + (index === 0 ? " · Newest" : ""))))))
      .when(pendingRows.length > 0 && !this.applied && !this.busy, el => el.child(v_flex().max_h(220).overflow_y_scrollbar().gap(10)
        .children(groupedRows(pendingRows))))
      .when(detailCount > 0 && !this.busy, el => el.child(v_flex().gap(8)
        .child(div().py(4).text_size(12).text_color(skipped ? t.blocked : t.muted).cursor_pointer()
          .on_click((_e, cx) => { this.showDetails = !this.showDetails; cx.notify(); })
          .child((this.showDetails ? "▾ " : "▸ ") + (skipped ? skipped + " unavailable" : waiting ? waiting + " waiting" : "Snapshot notes")))
        .when(this.showDetails, el => el.child(v_flex().max_h(220).overflow_y_scrollbar().gap(10)
          .children(groupedRows(details, true))
          .when(missingRefs.size > 0, el => el.child(div().text_size(12).text_color(t.muted)
            .child("Save again while your agents are running to update missing conversation IDs.")))
          .children(warnings.map(w => div().text_size(11).text_color(t.muted).child(w)))))))
      .child(h_flex().gap(6).pt(12).border_t(1).border_color(t.border)
        .child(button(this.error ? "Try again" : "Check again", saved ? "restore" : "status"))
        .child(div().flex_1())
        .when(done, el => el.child(div().px(16).py(8).rounded(6).text_size(12).bg(t.accent).text_color(t.accent_foreground)
          .cursor_pointer().on_click(() => closeOverlay(props().overlay)).child("Done")))
        .when(!done && Boolean(saved), el => el.child(button(this.busy ? this.activity : pending ? "Restore " + pending + (pending === 1 ? " pane" : " panes") : this.preview?.layout_changed ? "Restore layout" : "Restore", "apply", true, canRestore))));
  }
}
