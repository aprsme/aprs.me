// Error Boundary Hook for Phoenix LiveView
// Catches JavaScript errors and displays fallback content

interface ErrorBoundaryContext {
  el: HTMLElement;
  errorHandler: (event: ErrorEvent) => void;
  unhandledRejectionHandler: (event: PromiseRejectionEvent) => void;
  pushEvent?: (event: string, payload: Record<string, unknown>) => void;
}

interface ErrorLike {
  message?: string;
  stack?: string;
}

const ErrorBoundary = {
  mounted(this: ErrorBoundaryContext) {
    // The content/fallback elements are looked up at use time, never cached:
    // LiveView patches this subtree on every re-render, so a reference captured
    // here would go stale and the fallback would be toggled on a detached node.

    this.errorHandler = handleGlobalError.bind(this);
    this.unhandledRejectionHandler = handleUnhandledRejection.bind(this);

    window.addEventListener("error", this.errorHandler, true);
    window.addEventListener(
      "unhandledrejection",
      this.unhandledRejectionHandler,
      true,
    );
  },

  destroyed(this: ErrorBoundaryContext) {
    if (this.errorHandler) {
      window.removeEventListener("error", this.errorHandler, true);
    }
    if (this.unhandledRejectionHandler) {
      window.removeEventListener(
        "unhandledrejection",
        this.unhandledRejectionHandler,
        true,
      );
    }
  },
};

function handleGlobalError(this: ErrorBoundaryContext, event: Event) {
  // Resource-load failures (failed tile <img>, script/img src) also reach the
  // window capture listener as plain Events, never ErrorEvents. Treating them
  // as crashes would hide the map on every failed tile and stopPropagation()
  // would swallow Leaflet's own tileerror handling.
  if (!(event instanceof ErrorEvent)) return;

  const error: ErrorLike = event.error || { message: event.message };

  if (isErrorInComponent.call(this, error, event)) {
    handleError.call(this, error);
    event.preventDefault();
    event.stopPropagation();
  }
}

function handleUnhandledRejection(
  this: ErrorBoundaryContext,
  event: PromiseRejectionEvent,
) {
  const error = event.reason as ErrorLike | undefined;
  // A rejected LiveView push is a connectivity hiccup, not a component crash:
  // its stack walks through the bundle's push callsite and would trip the
  // stack-match check below.
  if (error && typeof error.message === "string" && /unable to push/i.test(error.message)) {
    event.preventDefault();
    return;
  }
  if (isErrorInComponent.call(this, error, event)) {
    handleError.call(this, error);
    event.preventDefault();
    event.stopPropagation();
  }
}

function isErrorInComponent(
  this: ErrorBoundaryContext,
  error: ErrorLike | undefined,
  event: Event,
): boolean {
  if (!error) return false;

  // DOM containment: for resource-load errors (and any error dispatched at
  // an element) the event target — or the composed path — tells us whether
  // the failure originated inside this boundary. `error.target` never
  // exists (target lives on the event, not the Error), and stack traces
  // never contain element ids, so the old checks could never fire.
  const target = event.target;
  if (target instanceof Node && this.el.contains(target)) {
    return true;
  }
  if (
    typeof event.composedPath === "function" &&
    event.composedPath().includes(this.el)
  ) {
    return true;
  }

  // Script errors target window, so containment rarely fires. Fall back to
  // the stack: an error inside a phx-hook of this boundary will carry the
  // hook's registered name OR the bundle file that owns it.
  if (error.stack) {
    const hooks = this.el.querySelectorAll("[phx-hook]");
    for (const hook of hooks) {
      const hookName = hook.getAttribute("phx-hook");
      if (hookName && error.stack.includes(hookName)) {
        return true;
      }
    }
    // Minified builds hide hook names, but bundle filenames survive in stacks.
    if (/(map-bundle|chart-bundle|app\.js|core-bundle)/.test(error.stack)) {
      return true;
    }
  }

  return false;
}

function handleError(
  this: ErrorBoundaryContext,
  error: ErrorLike | undefined,
) {
  console.error("Error caught by boundary:", error);

  const content = this.el.querySelector<HTMLElement>(".error-boundary-content");
  const fallback = this.el.querySelector<HTMLElement>(".error-boundary-fallback");

  if (content) {
    content.style.display = "none";
  }
  if (fallback) {
    fallback.classList.remove("hidden");
  }

  if (this.pushEvent && typeof this.pushEvent === "function") {
    try {
      this.pushEvent("error_boundary_triggered", {
        message: error?.message || "Unknown error",
        stack: error?.stack || "No stack trace",
        component_id: this.el?.id || "unknown",
      });
    } catch (e) {
      console.error("Failed to send error to server:", e);
    }
  }
}

export default ErrorBoundary;
