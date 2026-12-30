/* AI-assisted update (Studio operations), model GPT-6, reasoning effort unavailable.
   Search, quick entry and report highlights enhance server-rendered pages.
   No storage, telemetry or network requests. */
(() => {
  'use strict';
  const root = document.querySelector('.ops, .ins');
  if (!root) return;
  root.classList.add('ops-ready');
  const byId = id => document.getElementById(id);
  const normalize = text => text.normalize('NFKD').replace(/\p{M}/gu, '').toLowerCase();
  const lists = new Map();

  for (const tools of root.querySelectorAll('[data-ops-tools]')) {
    const list = tools.closest('[data-ops-list]');
    const input = tools.querySelector('input');
    const select = tools.querySelector('select');
    const status = tools.querySelector('[role=status]');
    const reset = tools.querySelector('button');
    const archive = list.querySelector('[data-archive]');
    const archiveLabel = archive?.querySelector('summary');
    const original = archiveLabel?.textContent;
    let archiveOpen = archive?.open;
    let filtering = false;
    const rows = Array.from(list.querySelectorAll('[data-status]'), row => ({
      row, tags: row.dataset.status.split(' '), archived: archive?.contains(row),
      // Index explicit fields or rendered text only. Form values may contain private links.
      text: normalize(row.dataset.search ?? row.textContent)
    }));
    function filter() {
      const words = normalize(input.value).split(/\s+/).filter(Boolean);
      const tag = select?.value;
      const active = Boolean(words.length || tag);
      let count = 0, past = 0;
      for (const {row, tags, archived, text} of rows) {
        const match = (!tag || tags.includes(tag)) && words.every(term => text.includes(term));
        row.hidden = !match;
        if (match) {
          count++;
          if (archived) past++;
        }
      }
      if (archive) {
        if (!filtering) archiveOpen = archive.open;
        archive.hidden = past === 0;
        archive.open = active ? past > 0 : archiveOpen;
        archiveLabel.textContent = active ? 'Past and cancelled · ' + past : original;
      }
      filtering = active;
      reset.hidden = !active;
      status.textContent = !active ? '' : count ? count + ' of ' + rows.length : 'No matches';
    }
    // Only predefined statuses are linkable. Guest names, references and
    // other free text stay out of the URL, history and request logs.
    function rememberStatus() {
      if (!list.id) return;
      const hash = '#' + list.id + (select?.value ? '-' + select.value : '');
      if (location.hash !== hash) history.replaceState(history.state, '', hash);
    }
    function choose(tag) {
      input.value = '';
      if (select) select.value = tag;
      filter();
    }
    lists.set(list, {choose, select});
    input.addEventListener('input', filter);
    select?.addEventListener('change', () => { filter(); rememberStatus(); });
    reset.addEventListener('click', () => { choose(''); rememberStatus(); input.focus(); });
    tools.hidden = false;
    filter();
  }

  for (const link of root.querySelectorAll('[data-ops-filter]')) {
    const list = byId(link.hash.slice(1));
    if (lists.has(list)) link.hash += '-' + link.dataset.opsFilter;
  }

  function navigate(hash) {
    if (!hash) return;
    let id;
    try { id = decodeURIComponent(hash.slice(1)); }
    catch { return; }
    const target = byId(id);
    for (const [list, {choose, select}] of lists) {
      if (target === list) choose('');
      if (target && list.contains(target) && target.closest('[hidden]')) {
        choose('');
        // The shell may have tried to scroll while this target was hidden.
        // Clearing a filter also restores the archive's previous open state.
        const archive = target.closest('[data-archive]');
        if (archive) archive.open = true;
        target.scrollIntoView({block: 'start'});
      }
      if (!select || !list.id || !id.startsWith(list.id + '-')) continue;
      const tag = id.slice(list.id.length + 1);
      if (Array.from(select.options).some(option => option.value === tag)) {
        choose(tag);
        list.scrollIntoView({block: 'start'});
      }
    }
    if (target?.matches('[data-ops-create]')) {
      target.open = true;
      target.querySelector('input:not([type=hidden])')?.focus({preventScroll: true});
    }
  }
  window.addEventListener('hashchange', () => navigate(location.hash));
  root.addEventListener('click', event => {
    if (event.defaultPrevented || event.ctrlKey || event.metaKey || event.altKey || event.shiftKey) return;
    const link = event.target.closest('a[href]');
    if (link?.href === location.href) navigate(link.hash);
  });
  navigate(location.hash);

  function startDraft(id, changes, focus) {
    const panel = byId(id);
    const form = panel.querySelector('form');
    const entries = Object.entries(changes).map(([name, value]) => [form.elements.namedItem(name), value]);
    if (entries.some(([field, value]) => field.value && field.value !== value)
        && !window.confirm('Replace the values you already entered in this form?')) return;
    for (const [field, value] of entries) field.value = value;
    panel.open = true;
    form.dispatchEvent(new Event('input'));
    panel.scrollIntoView({block: 'start'});
    form.elements.namedItem(focus).focus({preventScroll: true});
  }
  for (const button of root.querySelectorAll('[data-repeat-class]')) {
    button.hidden = false;
    button.addEventListener('click', () => {
      const {start, end, area, capacity, description} = button.dataset;
      startDraft('create-class', {date: '', start, end, area, capacity, description}, 'date');
    });
  }
  for (const button of root.querySelectorAll('[data-add-area]')) {
    button.hidden = false;
    button.addEventListener('click', () => startDraft('new-venue', {area: button.dataset.addArea}, 'name'));
  }

  const classForm = byId('create-class')?.querySelector('form');
  if (classForm) {
    const {start, end, area} = classForm.elements;
    const preview = classForm.querySelector('[data-area-label]');
    const initial = preview.textContent;
    const addresses = new Map(Array.from(area.list.options, option => [option.value, option.label]));
    const update = () => {
      end.setCustomValidity(start.value && end.value && end.value <= start.value ? 'Choose an end time after the start time.' : '');
      const key = area.value.trim();
      const location = addresses.get(key);
      preview.textContent = !key ? initial : location && location !== key
        ? 'Students see ' + location + '.'
        : 'Students see the area only. Match one active venue to show an address.';
    };
    classForm.addEventListener('input', update);
    update();
  }

  const scope = byId('invitation-scope');
  if (scope) {
    const slot = byId('invitation-slot');
    const ticket = byId('ticket-price');
    const fee = byId('referral-fee');
    const preview = byId('invitation-preview');
    const amount = new Intl.NumberFormat('en-GB', {style: 'currency', currency: 'GBP'});
    const update = () => {
      slot.required = scope.value === 'event';
      slot.disabled = !slot.required;
      slot.closest('label').hidden = !slot.required;
      const total = Math.round(Number(ticket.value) * 100);
      const referral = Math.round(Number(fee.value) * 100);
      const outside = ticket.value && !ticket.validity.patternMismatch && (total < 30 || total > 8000);
      ticket.setCustomValidity(outside ? 'Enter a price from £0.30 to £80.' : '');
      const excess = ticket.validity.valid && !fee.validity.patternMismatch && referral > total;
      fee.setCustomValidity(excess ? 'The fee cannot exceed the ticket price.' : '');
      preview.textContent = outside ? ticket.validationMessage : excess ? fee.validationMessage : ticket.validity.valid && fee.validity.valid
        ? 'Guest pays ' + amount.format(total / 100) + ' · After referral fee ' + amount.format((total - referral) / 100) + ' before other charges.'
        : 'The referral fee comes out of the total ticket price.';
    };
    scope.form.addEventListener('input', update);
    update();
  }

  if (root.matches('.ins')) {
    // Chart details are mirrored in the tables. Highlight both chart and
    // row without treating user-controlled page names as CSS selectors.
    const tip = document.createElement('div');
    tip.className = 'ins-tip';
    tip.hidden = true;
    tip.setAttribute('aria-hidden', 'true');
    document.body.append(tip);
    let current = null;
    function clear() {
      for (const mark of root.querySelectorAll('.ins-hl')) mark.classList.remove('ins-hl');
      tip.hidden = true;
      current = null;
    }
    function show(event) {
      const target = event.target.closest('[data-win],[data-tip]');
      if (target !== current) {
        clear();
        if (!target) return;
        current = target;
        if (target.dataset.win) {
          const page = target.closest('[data-page]');
          for (const mark of page.querySelectorAll('[data-win]')) {
            if (mark.dataset.win === target.dataset.win) mark.classList.add('ins-hl');
          }
        }
        tip.textContent = target.dataset.tip || '';
        tip.hidden = !tip.textContent;
      }
      if (tip.hidden) return;
      const x = Math.min(event.clientX + 12, innerWidth - tip.offsetWidth - 12);
      const y = event.clientY + tip.offsetHeight + 25 < innerHeight
        ? event.clientY + 12 : event.clientY - tip.offsetHeight - 12;
      tip.style.left = Math.max(12, x) + 'px';
      tip.style.top = Math.max(12, y) + 'px';
    }
    root.addEventListener('pointermove', event => { if (event.pointerType === 'mouse') show(event); });
    root.addEventListener('pointerdown', show);
    root.addEventListener('pointerleave', clear);
    document.addEventListener('keydown', clear);
    window.addEventListener('scroll', clear, {passive: true});
  }
})();
