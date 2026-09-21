// Hook for the map control drawer (`#slideover-panel`).
//
// The drawer is a persistent sidebar at `lg` and above but a true modal below
// it (a `lg:hidden` backdrop covers the map). The server cannot know the
// viewport, so it renders the non-modal default — `role="complementary"`, no
// focus trap — and this hook upgrades the drawer to a modal dialog only while
// it is both open and below the `lg` breakpoint.
//
// Doing this unconditionally would be actively harmful: `aria-modal="true"` on
// a permanently-open desktop sidebar hides the map from assistive technology,
// and a permanent Tab trap strands keyboard users inside the sidebar.

const MOBILE_QUERY = "(max-width: 1023px)";

const FOCUSABLE_SELECTOR = [
  "a[href]",
  "button:not([disabled])",
  "input:not([disabled])",
  "select:not([disabled])",
  "textarea:not([disabled])",
  '[tabindex]:not([tabindex="-1"])',
].join(",");

interface MapDrawerContext {
  el: HTMLElement;
  mediaQuery: MediaQueryList | null;
  onMediaChange: () => void;
  onKeydown: (event: KeyboardEvent) => void;
}

const MapDrawer = {
  mounted(this: MapDrawerContext) {
    this.mediaQuery = window.matchMedia
      ? window.matchMedia(MOBILE_QUERY)
      : null;

    this.onMediaChange = () => syncModalState.call(this);
    this.onKeydown = (event: KeyboardEvent) => trapTab.call(this, event);

    this.mediaQuery?.addEventListener("change", this.onMediaChange);
    // Listen on document, not the drawer: a keydown only reaches the drawer
    // when focus is already inside it, so a drawer-level listener could
    // never catch focus escaping from outside the modal.
    document.addEventListener("keydown", this.onKeydown);

    syncModalState.call(this);
  },

  // LiveView restores the server-rendered attributes on every patch, so the
  // client-only dialog semantics have to be re-applied afterwards.
  updated(this: MapDrawerContext) {
    syncModalState.call(this);
  },

  destroyed(this: MapDrawerContext) {
    this.mediaQuery?.removeEventListener("change", this.onMediaChange);
    document.removeEventListener("keydown", this.onKeydown);
  },
};

function isModal(this: MapDrawerContext): boolean {
  return (
    this.el.dataset.slideoverOpen === "true" && this.mediaQuery?.matches === true
  );
}

function syncModalState(this: MapDrawerContext) {
  if (isModal.call(this)) {
    this.el.setAttribute("role", "dialog");
    this.el.setAttribute("aria-modal", "true");
  } else {
    this.el.setAttribute("role", "complementary");
    this.el.removeAttribute("aria-modal");
  }
}

function trapTab(this: MapDrawerContext, event: KeyboardEvent) {
  if (event.key !== "Tab" || !isModal.call(this)) {
    return;
  }

  const items = Array.from(
    this.el.querySelectorAll<HTMLElement>(FOCUSABLE_SELECTOR),
  ).filter((el) => el.offsetParent !== null);

  if (items.length === 0) {
    // A modal with nothing focusable must still not let Tab move focus.
    event.preventDefault();
    return;
  }

  const first = items[0];
  const last = items[items.length - 1];
  const active = document.activeElement;

  if (!active || !this.el.contains(active)) {
    // Focus is outside the drawer while it is modal — pull it back in.
    event.preventDefault();
    (event.shiftKey ? last : first).focus();
  } else if (event.shiftKey && active === first) {
    event.preventDefault();
    last.focus();
  } else if (!event.shiftKey && active === last) {
    event.preventDefault();
    first.focus();
  } else if (!items.includes(active as HTMLElement)) {
    // Focused on a non-focusable element inside the drawer (e.g. tabindex=-1);
    // the browser's next pick could land outside, so redirect explicitly.
    event.preventDefault();
    (event.shiftKey ? last : first).focus();
  }
}

export default MapDrawer;
