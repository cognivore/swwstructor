// StickyWM.Sticky.stickyStep, applied to precomputed DOM anchors. CSS Grid
// always owns each window's original space, including while it is translated.
(() => {
  const stage = document.querySelector(".sww-stage[data-responsive]");
  if (!stage) return;
  const gap = Number(stage.dataset.stickyGap);
  const windows = new Map(
    Array.from(stage.querySelectorAll("[data-win]"), el => [el.dataset.win, el])
  );
  const pins = Array.from(stage.querySelectorAll("[data-sticky]"), el => ({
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
