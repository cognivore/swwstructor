// The page grid pins navigation natively. Only windows with a separate
// release boundary need StickyWM.Sticky.stickyStep and cached DOM anchors.
(() => {
  const stage = document.querySelector(".sww-stage[data-responsive]");
  if (!stage) return;
  const bars = [];
  const bounded = [];
  for (const el of stage.querySelectorAll("[data-sticky]")) {
    const row = el.parentElement;
    // Test the applied rule so older browsers and custom layouts can fall
    // back to the bounded algorithm. Never translate a native sticky row.
    if (row?.dataset.section === "navStrip" && getComputedStyle(row).position === "sticky") {
      bars.push(row);
    } else {
      bounded.push(el);
    }
  }
  if (bars.length) {
    // Reserve the actual (possibly wrapped) height for anchors and focus.
    // This changes scroll padding only, never the position of the bar.
    const reserve = () => {
      const height = Math.max(...bars.map(row => row.offsetHeight));
      document.documentElement.style.setProperty("--sww-nav-height", height + "px");
    };
    if (window.ResizeObserver) {
      const observer = new ResizeObserver(reserve);
      bars.forEach(row => observer.observe(row));
    } else {
      window.addEventListener("resize", reserve);
      if (document.fonts) document.fonts.ready.then(reserve);
    }
    reserve();
  }
  if (!bounded.length) return;

  const gap = Number(stage.dataset.stickyGap);
  const windows = new Map(
    Array.from(stage.querySelectorAll("[data-win]"), el => [el.dataset.win, el])
  );
  const pins = bounded.map(el => ({
    el,
    offset: Number(el.dataset.stickyOffset),
    refs: el.dataset.stickyRefs.split(/\s+/).map(id => windows.get(id)).filter(Boolean),
    phase: "before",
    shift: 0,
  }));

  function step(phase, pin, release, y) {
    if (phase === "before") return y >= pin ? "pinned" : "before";
    if (phase === "after") return y <= release - gap ? "pinned" : "after";
    if (y <= pin - gap) return "before";
    return y >= release ? "after" : "pinned";
  }

  function scroll() {
    const y = window.scrollY;
    for (const item of pins) {
      const { el, pin, release } = item;
      // A page jump can cross both boundaries in one frame.
      let phase = "before";
      if (release > pin) {
        phase = step(item.phase, pin, release, y);
        phase = step(phase, pin, release, y);
      }
      const shift = phase === "before" ? 0 : phase === "after" ? release - pin
        : Math.max(0, Math.min(y, release) - pin);
      if (shift !== item.shift) {
        el.style.transform = shift ? "translateY(" + shift + "px)" : "";
        item.shift = shift;
      }
      if (phase !== item.phase) {
        if (phase === "pinned") el.dataset.pinned = "1";
        else delete el.dataset.pinned;
        item.phase = phase;
      }
    }
  }

  // offsetTop observes the grid slot, unaffected by its sticky transform.
  // No DOM geometry is read in the per-scroll path.
  function measure() {
    const origin = stage.getBoundingClientRect().top + window.scrollY;
    for (const item of pins) {
      const { el, offset, refs } = item;
      const bottom = refs.reduce((end, ref) => Math.max(end, ref.offsetTop + ref.offsetHeight), 0);
      item.pin = origin + el.offsetTop - offset;
      item.release = origin + bottom - el.offsetHeight - offset;
    }
    scroll();
  }

  let scheduled = false;
  window.addEventListener("scroll", () => {
    if (scheduled) return;
    scheduled = true;
    requestAnimationFrame(() => { scheduled = false; scroll(); });
  }, { passive: true });
  if (window.ResizeObserver) {
    const observer = new ResizeObserver(measure);
    observer.observe(stage);
    windows.forEach(el => observer.observe(el));
  } else {
    window.addEventListener("resize", measure);
    if (document.fonts) document.fonts.ready.then(measure);
  }
  measure();
})();
