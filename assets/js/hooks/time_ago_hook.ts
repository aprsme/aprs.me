// Hook to automatically update time ago displays

interface TimeAgoHookContext {
  el: HTMLElement;
  timer: ReturnType<typeof setTimeout> | null;
}

const TimeAgoHook = {
  mounted(this: TimeAgoHookContext) {
    this.timer = null;
    startTimer.call(this);
  },

  destroyed(this: TimeAgoHookContext) {
    stopTimer.call(this);
  },

  updated(this: TimeAgoHookContext) {
    stopTimer.call(this);
    startTimer.call(this);
  },
};

function startTimer(this: TimeAgoHookContext) {
  const timestampStr = this.el.dataset.timestamp;
  if (!timestampStr) {
    return;
  }

  const timestampMs = new Date(timestampStr).getTime();
  if (Number.isNaN(timestampMs)) {
    return;
  }

  const updateTimeAgo = () => {
    const nowMs = Date.now();
    const diffSeconds = Math.max(0, Math.floor((nowMs - timestampMs) / 1000));

    this.el.textContent = formatTimeAgo(diffSeconds);

    const nextDelay = getNextUpdateDelay(diffSeconds);
    this.timer = setTimeout(updateTimeAgo, nextDelay);
  };

  updateTimeAgo();
}

// The server renders these times through gettext in the page's locale; format
// the refreshed text in the same locale (the layout sets <html lang>) rather
// than overwriting it with English.
function formatTimeAgo(diffSeconds: number): string {
  const formatter = new Intl.RelativeTimeFormat(
    document.documentElement.lang || "en",
    { numeric: "always" },
  );

  if (diffSeconds < 60) {
    return formatter.format(-diffSeconds, "second");
  }
  if (diffSeconds < 3600) {
    return formatter.format(-Math.floor(diffSeconds / 60), "minute");
  }
  if (diffSeconds < 86400) {
    return formatter.format(-Math.floor(diffSeconds / 3600), "hour");
  }
  return formatter.format(-Math.floor(diffSeconds / 86400), "day");
}

function stopTimer(this: TimeAgoHookContext) {
  if (this.timer) {
    clearTimeout(this.timer);
    this.timer = null;
  }
}

function getNextUpdateDelay(diffSeconds: number): number {
  if (diffSeconds < 60) {
    return 1000;
  }

  if (diffSeconds < 3600) {
    return (60 - (diffSeconds % 60)) * 1000;
  }

  if (diffSeconds < 86400) {
    return (3600 - (diffSeconds % 3600)) * 1000;
  }

  return (86400 - (diffSeconds % 86400)) * 1000;
}

export default TimeAgoHook;
