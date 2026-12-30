// One controller per class window. The selected date, venue and page are
// local to this instance, even for repeated includes. Browser controls own
// all input values. Neither a resize nor a font load replaces a form.
(() => {
  const stage = document.querySelector(".sww-stage[data-responsive]");
  if (!stage) return;

  function bind(group) {
    const cards = Array.from(group.querySelectorAll("[data-class-card]"));
    const dates = Array.from(group.querySelectorAll("[data-class-index]"));
    if (!cards.length || cards.length !== dates.length) return;
    const items = cards.map((card, i) => ({
      card, tab: dates[i], input: card.querySelector("input[name=slot]"),
    }));
    const redeem = group.dataset.upcomingMode === "redeem";
    const chips = group.querySelectorAll("[data-class-filter-chip]");
    const pages = group.querySelectorAll("[data-class-page]");
    const month = group.querySelector(".sww-class-month");
    let venue = "";
    let anchor = items.find(item => item.input.checked) || items[0];
    let shown = items;
    let page = 0;
    let per = count(group.clientWidth);

    function count(width) {
      return Math.max(1, Math.min(7, Math.floor((width - 80) / 50)));
    }

    function refresh() {
      const index = shown.indexOf(anchor);
      const start = Math.max(0, Math.min(index - 1, shown.length - 3));
      const visible = new Set(shown.slice(start, start + 3));
      const row = shown.slice(page * per, (page + 1) * per);
      const active = redeem ? shown.find(item => item.input.checked) : anchor;
      const focus = row.includes(active) ? active : row.includes(anchor) ? anchor : row[0];
      for (const item of items) {
        const { card, tab } = item;
        card.classList.toggle("sww-class-current", item === anchor);
        card.classList.toggle("sww-class-inwin", visible.has(item));
        tab.classList.toggle("sww-class-date-inwin", visible.has(item));
        tab.setAttribute("aria-checked", String(item === active));
        tab.tabIndex = item === focus ? 0 : -1;
        tab.hidden = !row.includes(item);
      }
      for (const btn of pages) {
        const next = page + Number(btn.dataset.classPage);
        btn.hidden = shown.length <= per;
        btn.disabled = next < 0 || next * per >= shown.length;
      }
      for (const chip of chips) {
        chip.setAttribute("aria-pressed", String(venue === chip.dataset.classFilterChip));
      }
      const first = row[0].tab.dataset.month;
      const last = row[row.length - 1].tab.dataset.month;
      const months = first === last ? first : first + " – " + last;
      const offset = page * per;
      const range = row.length === 1 ? "Date " + (offset + 1)
        : "Dates " + (offset + 1) + "–" + (offset + row.length);
      const label = shown.length <= per ? months : months + " · " + range + " of " + shown.length;
      if (month.textContent !== label) month.textContent = label;
    }

    function follow(item) {
      anchor = item;
      page = Math.floor(shown.indexOf(item) / per);
      refresh();
    }

    function select(item, focus) {
      if (redeem) {
        items.forEach(other => other.input.setCustomValidity(""));
        item.input.checked = true;
      }
      follow(item);
      if (focus) item.tab.focus({ preventScroll: true });
    }

    for (const item of items) {
      item.tab.addEventListener("click", () => select(item, true));
      item.tab.addEventListener("keydown", event => {
        const index = shown.indexOf(item);
        const n = shown.length;
        const target = {
          ArrowLeft: (index + n - 1) % n, ArrowRight: (index + 1) % n,
          Home: 0, End: n - 1,
        }[event.key];
        if (typeof target !== "number") return;
        event.preventDefault();
        select(shown[target], true);
      });
      if (redeem) {
        // Native validation must never try to focus a radio on a hidden card.
        item.input.required = false;
        item.input.addEventListener("change", () => select(item, false));
      }
    }

    for (const button of pages) {
      button.addEventListener("click", () => {
        const next = page + Number(button.dataset.classPage);
        if (next < 0 || next * per >= shown.length) return;
        page = next;
        refresh();
      });
    }
    for (const chip of chips) {
      chip.addEventListener("click", () => {
        const choice = chip.dataset.classFilterChip;
        venue = choice === venue ? "" : choice;
        shown = items.filter(item => !venue || item.card.dataset.classFilter === venue);
        if (redeem) {
          for (const item of items) {
            item.input.setCustomValidity("");
            if (venue && item.card.dataset.classFilter !== venue) item.input.checked = false;
          }
        }
        follow(shown.includes(anchor) ? anchor : shown[0]);
      });
    }

    if (redeem) {
      group.closest("form").addEventListener("submit", event => {
        if (shown.some(item => item.input.checked)) return;
        event.preventDefault();
        anchor.input.setCustomValidity("Choose a class first.");
        anchor.input.reportValidity();
      });
    } else {
      for (const form of group.querySelectorAll(".sww-class-book")) {
        function updatePrice() {
          const selected = form.querySelector("input[name=price]:checked");
          if (!selected) return;
          const { amount, currency, priceLabel } = selected.dataset;
          form.elements.expectedAmount.value = amount;
          form.elements.expectedCurrency.value = currency;
          form.querySelector(".sww-class-submit").textContent =
            (form.dataset.bookLabel || "Book") + " " + form.dataset.bookDate + " — " + priceLabel;
        }
        form.addEventListener("change", updatePrice);
        updatePrice();
      }
    }

    function resize() {
      const next = count(group.clientWidth);
      if (next === per) return;
      per = next;
      follow(anchor);
    }
    group.classList.add("sww-upcoming-enhanced");
    follow(anchor);
    if (window.ResizeObserver) new ResizeObserver(resize).observe(group);
    else window.addEventListener("resize", resize);
  }

  stage.querySelectorAll("[data-upcoming]").forEach(bind);
  const form = stage.querySelector("form.sww-sched");
  if (!form) return;
  function readBookingLink() {
    const match = /^#booking=([A-Z0-9]{4}-[A-Z0-9]{4})$/.exec(location.hash);
    if (match) form.elements.code.value = match[1];
    if (match || location.hash === "#redeem") form.scrollIntoView({ block: "start" });
  }
  window.addEventListener("hashchange", readBookingLink);
  readBookingLink();
})();
