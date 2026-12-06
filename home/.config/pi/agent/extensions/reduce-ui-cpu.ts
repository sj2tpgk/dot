import type { ExtensionAPI, ExtensionContext, TUI, Theme, Component } from "@earendil-works/pi-coding-agent";

// Reduce UI CPU usage.
//
// Pi's TUI coalesces requestRender() calls but renders at up to ~60fps
// (TuiBase.MIN_RENDER_INTERVAL_MS = 16). During token streaming that means
// a full screen diff up to 60 times/second, which is CPU-heavy.
//
// TuiBase is not exported, so we reach it via the live TUI instance passed
// to widget factories: walk the constructor chain to the class that owns the
// static MIN_RENDER_INTERVAL_MS and raise it. The value is read on every
// frame, so changes apply live, starting from the next frame.

const THROTTLED_MS = 60000;
let intervalMs = -1;
let defaultMs = -1;
let tuiClass: (typeof Function & { MIN_RENDER_INTERVAL_MS?: number }) | null = null;

function applyInterval(): void {
  if (tuiClass) {
    if (defaultMs < 0) defaultMs = tuiClass.MIN_RENDER_INTERVAL_MS;
    if (intervalMs < 0) {
      if (defaultMs > 0) tuiClass.MIN_RENDER_INTERVAL_MS = defaultMs;
    } else {
      tuiClass.MIN_RENDER_INTERVAL_MS = intervalMs;
    }
  }
}

function findTuiBase(tui: unknown): void {
  if (tuiClass) return;
  let cls: (typeof Function & { MIN_RENDER_INTERVAL_MS?: number }) | null =
    Object.getPrototypeOf(tui as object)?.constructor ?? null;
  while (cls && !Object.getOwnPropertyDescriptor(cls, "MIN_RENDER_INTERVAL_MS")) {
    cls = Object.getPrototypeOf(cls);
  }
  if (cls) {
    tuiClass = cls;
    applyInterval(); // TODO ?
  }
}

const invisible: Component = { render: () => [] };

export default function (pi: ExtensionAPI) {
  pi.on("session_start", (_event: unknown, ctx: ExtensionContext) => {
    // Register a zero-height widget purely to receive the live TUI instance.
    ctx.ui.setWidget("ui-render-throttle", (tui: TUI, _theme: Theme) => {
      findTuiBase(tui);
      return invisible;
    });
  });

  pi.registerCommand("ui-throttle", {
    description: `Toggle TUI render throttling (${THROTTLED_MS}ms <-> no throttling)`,
    handler: async (args, ctx) => {
      intervalMs = intervalMs < 0 ? THROTTLED_MS : -1;
      applyInterval();
      ctx.ui.notify("UI render throttle: " + (intervalMs < 0 ? `default restored (${defaultMs}ms)` : `throttled (${intervalMs}ms)`));
    },
  });
}
