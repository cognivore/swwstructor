/* AI-generated JavaScript, model GPT-6, reasoning effort unavailable.
   Studio progressively enhances ordinary navigation, links and forms. */
(() => {
  'use strict';
  const byId = id => document.getElementById(id);
  const one = selector => document.querySelector(selector);
  const all = selector => [...document.querySelectorAll(selector)];
  const password = byId('studio-password');
  if (password) {
    one('.studio-login-host span').textContent = location.host;
    const eye = one('.studio-password button');
    eye.hidden = false;
    eye.addEventListener('click', () => {
      const visible = password.type === 'password';
      password.type = visible ? 'text' : 'password';
      eye.setAttribute('aria-label', visible ? 'Hide password' : 'Show password');
      password.focus();
    });
    return;
  }

  const rail = byId('studio-rail');
  if (!rail) return;
  const menu = one('.studio-menu');
  const mobile = matchMedia('(max-width: 900px)');
  const routes = all('#studio-rail [data-route]');
  const menuOpen = () => document.body.classList.contains('studio-nav-open');
  const dialogSupported = typeof window.HTMLDialogElement?.prototype.showModal === 'function';

  function toggleRail(open) {
    const restore = menuOpen();
    document.body.classList.toggle('studio-nav-open', open);
    menu.setAttribute('aria-expanded', String(open));
    for (const region of all('.studio-toolbar, #studio-content, .studio-skip')) region.inert = open;
    if (open) {
      rail.setAttribute('role', 'dialog');
      rail.setAttribute('aria-modal', 'true');
      rail.querySelector('.studio-close-nav').focus();
    } else {
      rail.removeAttribute('role');
      rail.removeAttribute('aria-modal');
      if (restore && mobile.matches) menu.focus({preventScroll: true});
    }
  }
  menu.addEventListener('click', event => {
    event.preventDefault();
    toggleRail(true);
  });
  rail.addEventListener('click', event => {
    const link = event.target.closest('a');
    if (!link || !menuOpen()) return;
    if (link.matches('.studio-close-nav')) event.preventDefault();
    toggleRail(false);
  });
  one('.studio-shade')?.addEventListener('click', () => toggleRail(false));
  mobile.addEventListener('change', () => toggleRail(false));

  function reveal(element) {
    for (let d = element.closest('details'); d; d = d.parentElement?.closest('details')) d.open = true;
  }
  function followHash() {
    const path = location.pathname;
    const hash = location.hash;
    const editing = path === '/admin/section' || path === '/admin/page';
    const partial = new URLSearchParams(location.search).get('path')?.startsWith('@partial:');
    const current = editing ? (partial ? 'blocks' : 'pages')
      : path === '/admin' ? (hash === '#site-details' ? 'settings' : ['#pages', '#new-page'].includes(hash) ? 'pages' : 'overview')
      : routes.find(a => a.pathname === path || path.startsWith(a.pathname + '/') && a.pathname !== '/admin')?.dataset.route;
    for (const route of routes) {
      if (route.dataset.route === current) route.setAttribute('aria-current', 'page');
      else route.removeAttribute('aria-current');
    }
    if (hash === '#studio-rail') {
      history.replaceState(history.state, '', path + location.search);
      if (mobile.matches) toggleRail(true);
      return;
    }
    if (!hash) return;
    let target;
    try { target = byId(decodeURIComponent(hash.slice(1))); }
    catch { return; } // A malformed fragment has no target.
    if (!target) return;
    reveal(target);
    if (target.id === 'new-page') target.elements.namedItem('title').focus({preventScroll: true});
    target.scrollIntoView({block: 'start'});
  }
  toggleRail(false);
  followHash();
  window.addEventListener('hashchange', followHash);
  document.addEventListener('click', event => {
    const link = event.target.closest('a[href]');
    if (link && link.hash && link.href === location.href) followHash();
    for (const d of all('.home-menu[open]')) if (!d.contains(event.target)) d.open = false;
  });
  for (const d of all('.home-menu')) {
    d.addEventListener('toggle', () => {
      if (d.open) d.classList.toggle('flip', innerHeight - d.getBoundingClientRect().bottom < 124);
    });
    d.addEventListener('focusout', event => {
      if (event.relatedTarget && !d.contains(event.relatedTarget) && !event.relatedTarget.closest('dialog')) d.open = false;
    });
  }
  document.addEventListener('keydown', event => {
    if (event.defaultPrevented || event.isComposing || one('dialog[open]')) return;
    if (menuOpen() && event.key === 'Tab') {
      const links = rail.querySelectorAll('a');
      const first = links[0], last = links[links.length - 1];
      if (document.activeElement === (event.shiftKey ? first : last)) {
        event.preventDefault();
        (event.shiftKey ? last : first).focus();
      }
    }
    if (event.key !== 'Escape') return;
    if (menuOpen()) toggleRail(false);
    else for (const d of all('.home-menu[open]')) {
      d.open = false;
      d.querySelector('summary').focus();
    }
  });

  const newPage = byId('new-page');
  if (newPage) {
    const title = newPage.elements.namedItem('title');
    const path = newPage.elements.namedItem('path');
    const paths = new Set(all('a.home-edit').map(a => new URL(a.href).searchParams.get('path')));
    const base = text => text.normalize('NFKD').replace(/[\u0300-\u036f]/g,'').toLowerCase();
    const checkPath = () => {
      const address = '/' + path.value.trim().replace(/^\/+/, '');
      path.setCustomValidity(paths.has(address) ? 'A page already uses this address. Choose another.' : '');
    };
    let custom = Boolean(path.value);
    path.addEventListener('input', () => { custom = Boolean(path.value); checkPath(); });
    title.addEventListener('input', () => {
      if (custom) return;
      const slug = base(title.value).replace(/[^a-z0-9]+/gu, '-').replace(/^-|-$/g, '');
      path.value = slug ? '/' + slug : '';
      checkPath();
    });
  }

  // Validate first, ask once, then submit through the original button. Do not
  // bypass form validation or a page-specific handler by calling form.submit().
  const confirm = byId('studio-confirm');
  let approved = null;
  document.addEventListener('submit', event => {
    const form = event.target, button = event.submitter;
    const message = button?.dataset.confirm || form.dataset.confirm;
    if (!message || (approved?.form === form && approved.button === button)) return;
    if (!dialogSupported && window.confirm(message)) return;
    event.preventDefault();
    event.stopImmediatePropagation();
    if (!dialogSupported || confirm.open) return;
    byId('studio-confirm-title').textContent = message;
    confirm.querySelector('[value=confirm]').textContent = button?.textContent.trim() || 'Confirm';
    confirm.returnValue = '';
    confirm.addEventListener('close', () => {
      if (confirm.returnValue !== 'confirm' || !form.isConnected || (button && (button.form !== form || button.disabled))) return;
      approved = {form, button};
      try { form.requestSubmit(button || undefined); }
      finally { approved = null; }
    }, {once: true});
    confirm.showModal();
  }, true);

  let toastTimeout;
  function toast(message) {
    const status = byId('studio-toast');
    if (!status) return;
    clearTimeout(toastTimeout);
    status.textContent = message;
    toastTimeout = setTimeout(() => { status.textContent = ''; }, 2500);
  }
  function node(tag, className, text = '') {
    const result = document.createElement(tag);
    result.className = className;
    result.textContent = text;
    return result;
  }

  // The server's showcaseOnly middleware enforces isolation. Match its local
  // editing and timetable actions here so the UI never invites a doomed POST.
  const previewActions = new Set([
    'site', 'section', 'theme', 'upload', 'page/new', 'page/delete', 'page/title',
    'section/new', 'section/delete', 'section/move', 'partial/new', 'partial/delete',
    'partial/share', 'partial/place', 'history/restore', 'media/delete',
    'bookings/create', 'bookings/slot', 'venues/save', 'venues/delete'
  ].map(path => '/admin/' + path));
  const connectedOnly = new Set([
    '#new-invitation', '#refunds', '#discount', '#reservation-emails',
    '#google', '#stripe-keys', '#webhook', '#gift-test'
  ]);
  const integrationPanels = all('#stripe-keys, #webhook, #gift-test, #reservation-emails, #google, #refunds');
  let connected = false;
  function showPreview(name) {
    const badge = name + ' preview';
    const path = location.pathname;
    const title = one('.studio-title');
    const group = node('span', 'studio-preview-title');
    title.before(group);
    group.append(title, node('span', 'studio-preview-badge', badge));
    one('.studio-view').setAttribute('aria-label', 'View site in a new tab (' + badge + ')');
    const remove = selector => all(selector).forEach(el => el.remove());
    const label = (selector, text) => {
      const el = one(selector);
      if (el) el.textContent = text;
    };
    const hint = text => {
      const heading = one('#studio-content .wrap > :is(.page-head,.edit-heading,header,h1)');
      heading?.after(node('p', 'studio-preview-hint', text));
    };
    const invite = one('.home-head a[href$="#new-invitation"]');
    if (invite) {
      invite.href = '/admin/media#upload';
      invite.replaceChildren(one('[data-route="media"] svg').cloneNode(true), 'Upload photos');
    }
    // Remove credential fields and integration instructions together. Keep
    // catalogue browsing and the local price picker available.
    for (const panel of integrationPanels) panel.remove();
    for (const link of all('.ops a[href], .home-alert[href]')) {
      if (connectedOnly.has(link.hash) || link.origin !== location.origin || link.matches('.ops-external')) link.remove();
    }
    if (path === '/admin/stripe') {
      remove('.ops-callout, .ops-metrics, #catalogue > details, #catalogue > p + p');
      label('#catalogue > h2', 'Sample catalogue');
      label('#catalogue > p', 'Try these sample prices in your class listings. This preview is disconnected from Stripe and cannot take payments.');
    } else if (path === '/admin/bookings') {
      hint('Schedule classes in this private preview only. Payments, refunds, emails and calendar sync are off.');
      for (const form of all('form[action="/admin/bookings/slot"][data-confirm]')) {
        form.dataset.confirm = form.dataset.confirm.replace('public schedule', 'preview schedule');
      }
    } else if (path === '/admin/venues') {
      hint('Venue changes stay in this preview. No emails go to these contacts.');
    } else if (path === '/admin/checkouts') {
      remove('.page-head a[href="/admin/checkouts"]');
      label('#pending > p', 'Checkout is off. This preview never charges customers.');
    } else if (path === '/admin/insights') {
      label('.ins-card > p', 'This private preview does not track visits, clicks or payments.');
    } else if (path === '/admin/invitations') {
      // Keep the price calculator usable without collecting a name or issuing a link.
      remove('.page-head + .hint, #new-invitation .actions');
      const calculator = byId('new-invitation');
      if (calculator) {
        calculator.open = true;
        calculator.removeAttribute('data-ops-create');
        const summary = calculator.querySelector('summary');
        summary.textContent = summary.dataset.command = 'Preview invitation pricing';
        byId('invitation-name')?.closest('label')?.remove();
      }
      hint('Try ticket prices and referral fees. Invitation links require checkout, which is off here.');
    } else if (path === '/admin/history') {
      hint('Restoring a version changes only this private preview.');
    } else {
      hint('Edit photos and text here. Publishing updates only this private preview.');
      const type = one('.edit-fields input[name=type]')?.value;
      if (type === 'stripeCatalog') {
        label('.edit-fields > p.muted', 'This grid uses the sample catalogue. Editing the title and introduction leaves the product catalogue unchanged.');
      } else if (type === 'upcomingClasses') {
        label('.edit-fields > p.muted', 'Choose sample prices from Shop & Stripe and manage dates in Bookings. Checkout is off in the preview.');
      } else if (type === 'scheduleClass') {
        label('.edit-fields > p.muted', 'Try class dates, times and venues here. Ticket redemption and calendar sync are off.');
      } else if (type === 'contact') {
        label('.edit-fields > p.hint', 'This preview hides the contact address from visitors.');
      }
    }
    for (const form of all('#studio-content form[method="post" i]')) {
      // Several Studio forms contain a control named "action".
      const url = new URL(form.getAttribute('action') || location.href, location.href);
      if (url.origin === location.origin && (previewActions.has(url.pathname) || url.pathname.startsWith('/admin/editor/v1/'))) continue;
      form.addEventListener('submit', event => event.preventDefault());
      if (form.closest('#new-invitation')) continue;
      form.replaceWith(node('p', 'hint', 'This action needs a connected site and is off in the private preview.'));
    }
    if (connectedOnly.has(location.hash)) {
      history.replaceState(history.state, '', location.pathname + location.search);
      window.scrollTo(0, 0);
    }
  }
  // Never offer a credential field while waiting for the authenticated mode.
  // Preserve panel geometry so connected pages can still follow deep links.
  const pending = [...integrationPanels, ...all('.ops-external, #new-invitation .actions')];
  for (const el of pending) el.classList.add('studio-checking-mode');
  const checkMode = new AbortController();
  const modeTimeout = setTimeout(() => checkMode.abort(), 6500);
  fetch('/admin/environment.json', {
    mode: 'same-origin', cache: 'no-store', redirect: 'error', signal: checkMode.signal
  })
    .then(response => response.ok ? response.json() : null)
    .catch(() => null)
    .then(env => {
      clearTimeout(modeTimeout);
      const mode = env?.schema === 'studio.environment.v1' ? env.mode : null;
      connected = mode === 'connected';
      if (mode === 'showcase') showPreview(typeof env.label === 'string' ? env.label : 'Private');
      else if (connected) for (const el of pending) el.classList.remove('studio-checking-mode');
      else if (pending.length) {
        for (const el of pending) el.remove();
        one('.ops > .page-head')?.after(node('p', 'flash error', 'Studio could not check the site connection. Reload to use integrations.'));
      }
      if (dialogSupported && palette.open) { local = localCommands(); render(); }
    });

  function manualCopy(text) {
    if (!dialogSupported) { window.prompt('Select and copy this text', text); return; }
    const box = document.createElement('dialog');
    box.id = 'studio-copy';
    box.setAttribute('aria-labelledby', 'studio-copy-title');
    const title = node('h2', '', 'Select and copy this text');
    title.id = 'studio-copy-title';
    const input = node('textarea', '');
    input.readOnly = true;
    input.value = text;
    input.setAttribute('aria-label', 'Text to copy');
    const close = node('button', '', 'Done');
    close.type = 'button';
    close.addEventListener('click', () => box.close());
    const actions = node('div', 'actions');
    actions.append(close);
    box.append(title, node('p', 'muted', 'Your browser couldn’t copy it automatically.'), input, actions);
    document.body.append(box);
    box.addEventListener('close', () => box.remove(), {once: true});
    box.showModal();
    input.select();
  }
  const copyButton = 'button[data-copy],button[data-copy-target],button[data-copy-url]';
  for (const button of all(copyButton)) button.hidden = false;
  document.addEventListener('click', async event => {
    const button = event.target.closest(copyButton);
    if (!button) return;
    event.preventDefault();
    const source = button.dataset.copyTarget ? byId(button.dataset.copyTarget) : null;
    const text = source ? (source.value ?? source.textContent) :
      button.dataset.copyUrl ? new URL(button.dataset.copyUrl, location.href).href : button.dataset.copy;
    if (!text) { toast('Nothing to copy'); return; }
    try { await navigator.clipboard.writeText(text); toast('Copied to clipboard'); }
    catch { manualCopy(text); }
  });

  if (!dialogSupported) return;
  const palette = byId('studio-commands');
  const trigger = one('.studio-search');
  const query = byId('studio-query');
  const results = byId('studio-results');
  const status = byId('studio-search-status');
  const note = byId('studio-search-note');
  const normalize = text => text.normalize('NFKD').replace(/[\u0300-\u036f]/g,'').toLowerCase().trim();
  const component = value => encodeURIComponent(value).replace(/%2F/g, '/');
  const command = (title, kind, icon, destination, keywords = '', detail = '') => Object.freeze({
    title, kind, icon, destination, detail,
    name: normalize(title), terms: normalize([kind, keywords, detail].join(' '))
  });
  const shortcuts = [
    ['New page', 'pages', '/admin#new-page', 'write add create website content'],
    ['New class', 'bookings', '/admin/bookings#create-class', 'add create date availability schedule lesson'],
    ['New invitation', 'invitations', '/admin/invitations#new-invitation', 'send create promo partner QR referral'],
    ['Upload media', 'media', '/admin/media#upload', 'add photos images pictures library'],
    ['New shared block', 'blocks', '/admin/template#new-block', 'add create partial template reusable'],
    ['New venue', 'venues', '/admin/venues#new-venue', 'create add location address kitchen'],
    ['View all classes', 'bookings', '/admin/bookings#slots', 'calendar dates schedule places availability'],
    ['Find tickets', 'bookings', '/admin/bookings#tickets', 'reservations customer guest booking names code search'],
    ['Review refunds', 'checkouts', '/admin/bookings#refunds', 'check stripe cancellation'],
    ['Reservation emails', 'invitations', '/admin/bookings#reservation-emails', 'notifications delivery retry recipients'],
    ['Cancellation discount', 'bookings', '/admin/bookings#discount', 'change price'],
    ['Google Calendar', 'bookings', '/admin/bookings#google', 'credentials events settings integration'],
    ['Product catalogue', 'stripe', '/admin/stripe#catalogue', 'shop catalog store prices'],
    ['Stripe keys', 'stripe', '/admin/stripe#stripe-keys', 'payments API secrets credentials'],
    ['Stripe webhook', 'stripe', '/admin/stripe#webhook', 'connection payments settings']
  ];
  function localCommands() {
    const actions = all('[data-command]').filter(el => el.dataset.command && !el.matches(':disabled') &&
      (connected || !el.closest('#new-invitation[data-ops-create]')) &&
      !el.closest('[hidden], [aria-disabled="true"], [aria-hidden="true"], .studio-checking-mode'));
    // An empty query followed by Enter must never submit a form. Explicit
    // search still finds publication and save commands by their exact name.
    const submits = el => el.matches('button:not([type]), button[type=submit], input[type=submit]') && el.form;
    const local = actions.filter(el => !submits(el))
      .map(el => command(el.dataset.command, 'On this page', 'edit', el, el.dataset.keywords));
    const writes = actions.filter(submits)
      .map(el => command(el.dataset.command, 'Confirm in form', 'edit', el, el.dataset.keywords));
    const links = routes.map(el => command(el.textContent.trim(), 'Go to', el.dataset.route, el, el.dataset.keywords));
    const view = command('View site', 'New tab', 'globe', one('.studio-view'), 'public preview website');
    const known = new Set(local.map(c => c.name));
    const add = shortcuts.filter(([title, , url]) => !known.has(normalize(title)) &&
      (connected || !connectedOnly.has(new URL(url, location.href).hash)))
      .map(([title, icon, url, keywords]) => command(title, 'Shortcut', icon, url, keywords));
    return [...local.slice(0, 4), ...add.slice(0, 4), ...links, view, ...local.slice(4), ...add.slice(4), ...writes];
  }
  // The authenticated index supplies display text and identifiers, never an
  // executable action or URL. Keep searching local actions on a version skew.
  function parseIndex(index) {
    if (index?.schema !== 'studio.commands.v1' || !Array.isArray(index.items) || index.items.length > 20000) return null;
    const parsed = [];
    for (const item of index.items) {
      if (!item || typeof item.path !== 'string' || item.path.length > 4096 ||
          [item.title, item.detail].some(t => typeof t !== 'string' || t.length > 320)) return null;
      const path = component(item.path);
      const title = item.title || item.detail || item.path;
      switch (item.kind) {
        case 'page':
        case 'block': {
          const block = item.kind === 'block';
          parsed.push(command(title, block ? 'Shared block' : 'Page', block ? 'blocks' : 'pages',
            '/admin/page?path=' + path, block ? 'edit reusable template partial' : 'edit website', block ? '' : item.detail));
          break;
        }
        case 'section':
          if (!Number.isSafeInteger(item.index) || item.index < 0) return null;
          parsed.push(command(title, 'Section', 'blocks', '/admin/section?path=' + path + '&i=' + item.index,
            'edit content ' + item.path, item.detail));
          break;
        case 'class':
          parsed.push(command(title, 'Class', 'bookings', '/admin/bookings#slot-' + path,
            'bookings calendar lesson ' + item.path, item.detail));
          break;
        default: return null;
      }
    }
    return parsed;
  }
  function score(c, search) {
    if (c.name === search) return 100;
    if (c.name.startsWith(search)) return 90;
    if (c.name.includes(search)) return 80;
    const tokens = search.split(/\s+/);
    let value = 0;
    for (const term of tokens) {
      if (c.name.includes(term)) value += 65;
      else if (c.terms.includes(term)) value += 40;
      else {
        // A compact abbreviation such as "bkg" can still find "Bookings".
        let start = -1, end = -1;
        if (term.length < 3) return -1;
        for (const char of term) {
          end = c.name.indexOf(char, end + 1);
          if (end < 0) return -1;
          if (start < 0) start = end;
        }
        if (end - start > 3 * term.length) return -1;
        value += 12;
      }
    }
    return value / tokens.length;
  }
  const icons = new Map(routes.map(a => [a.dataset.route, a.querySelector('svg')]));
  icons.set('edit', one('.studio-view svg'));
  icons.set('globe', one('.studio-view svg'));
  let local = [], content = [], visible = [];
  let selected = -1, moved = false, indexNote = '', request;
  function select(index, scroll) {
    const previous = results.children[selected];
    if (previous) previous.setAttribute('aria-selected', 'false');
    const option = results.children[index];
    selected = option ? index : -1;
    if (!option) { query.removeAttribute('aria-activedescendant'); return; }
    option.setAttribute('aria-selected', 'true');
    query.setAttribute('aria-activedescendant', option.id);
    if (scroll) option.scrollIntoView({block: 'nearest'});
  }
  function render(keepSelection = false) {
    const search = normalize(query.value);
    const previous = keepSelection && moved && visible[selected];
    if (!keepSelection) moved = false;
    const matches = search ? [...local, ...content].map(c => [c, score(c, search)])
      .filter(([, rank]) => rank >= 0).sort((a,b) => b[1] - a[1]).map(([c]) => c) : local;
    visible = matches.slice(0, 60);
    const rows = visible.map((c, index) => {
      const row = node('div', 'studio-result');
      row.id = 'studio-option-' + index;
      row.setAttribute('role', 'option');
      row.setAttribute('aria-selected', 'false');
      const text = node('span', 'studio-result-text');
      text.append(node('span', '', c.title));
      if (c.detail) text.append(node('span', 'studio-result-detail', c.detail));
      row.append(icons.get(c.icon).cloneNode(true), text, node('span', 'studio-result-kind', c.kind));
      row.addEventListener('pointermove', event => {
        if (event.pointerType !== 'touch' && selected !== index) { moved = true; select(index, false); }
      });
      row.addEventListener('click', () => run(c));
      return row;
    });
    results.replaceChildren(...rows);
    if (!previous) results.scrollTop = 0;
    select(Math.max(0, visible.indexOf(previous)), Boolean(previous));
    status.textContent = matches.length + (matches.length === 1 ? ' result' : ' results');
    note.textContent = indexNote || (matches.length > visible.length ? 'Showing 60 results. Type more to narrow the list.'
      : rows.length ? '' : 'No matches. Try a page title, class date or action.');
  }
  async function loadContent(controller) {
    const timeout = setTimeout(() => controller.abort(), 6500);
    try {
      const response = await fetch('/admin/commands.json', {
        mode: 'same-origin', cache: 'no-store', redirect: 'error', signal: controller.signal
      });
      if (!response.ok) throw new Error('Could not load the Studio index.');
      const source = await response.text();
      const commands = source.length < 4 * 1024 * 1024 && parseIndex(JSON.parse(source));
      if (request !== controller) return;
      if (commands) { content = commands; indexNote = ''; }
      else indexNote = 'This site index is unsupported. You can still use navigation and shortcuts.';
    } catch {
      if (request !== controller) return;
      indexNote = 'Site content is unavailable. Reopen search to retry, or use navigation and shortcuts.';
    } finally { clearTimeout(timeout); }
    if (palette.open) render(true);
  }
  function run(c) {
    if (!c) return;
    const action = c.destination;
    palette.close();
    if (typeof action === 'string') {
      if (new URL(action, location.href).href === location.href) followHash();
      else location.assign(action);
      return;
    }
    if (!action.isConnected || action.matches(':disabled') || action.closest('[hidden]')) {
      toast('This action is no longer available');
      return;
    }
    reveal(action);
    if (c.kind === 'Confirm in form' || action.matches('summary,input:not([type=submit],[type=button],[type=file]),select,textarea,[contenteditable=true]')) {
      action.scrollIntoView({block: 'center'});
      action.focus({preventScroll: true});
    } else action.click();
  }
  function openSearch() {
    if (palette.open || one('dialog[open]')) return;
    if (menuOpen()) toggleRail(false);
    query.value = '';
    content = [];
    local = localCommands();
    indexNote = 'Loading site content…';
    palette.showModal();
    query.focus();
    render();
    request = new AbortController();
    loadContent(request);
  }
  trigger.hidden = false;
  if (/Mac|iPhone|iPad|iPod/.test(navigator.platform)) trigger.querySelector('kbd').textContent = '⌘ K';
  trigger.setAttribute('aria-label', 'Search or jump to… ' + trigger.querySelector('kbd').textContent);
  trigger.addEventListener('click', openSearch);
  palette.querySelector('.quiet').addEventListener('click', () => palette.close());
  palette.addEventListener('close', () => {
    if (palette.open) return;
    request?.abort();
    request = null;
    query.value = '';
    local = content = visible = [];
    results.replaceChildren();
  });
  palette.addEventListener('click', event => {
    if (event.target !== palette) return;
    const r = palette.getBoundingClientRect();
    if (event.clientX < r.left || event.clientX > r.right || event.clientY < r.top || event.clientY > r.bottom) palette.close();
  });
  query.addEventListener('input', () => render());
  query.addEventListener('keydown', event => {
    if (event.isComposing) return;
    if (event.key === 'Enter') {
      event.preventDefault();
      run(visible[selected]);
    } else if (visible.length && (event.key === 'ArrowUp' || event.key === 'ArrowDown')) {
      event.preventDefault();
      moved = true;
      const delta = event.key === 'ArrowUp' ? -1 : 1;
      select((selected + delta + visible.length) % visible.length, true);
    }
  });
  document.addEventListener('keydown', event => {
    if (event.isComposing || event.altKey || event.repeat) return;
    const edit = event.target.closest('input,textarea,select,[contenteditable],[role=textbox]');
    const match = (event.ctrlKey || event.metaKey) ? event.key.toLowerCase() === 'k' : !edit && event.key === '/';
    if (!match || (!palette.open && one('dialog[open]'))) return;
    event.preventDefault();
    event.stopPropagation();
    if (palette.open) palette.close();
    else openSearch();
  }, true);
})();
