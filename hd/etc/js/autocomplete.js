/**
 * autocomplete.js — GeneWeb RPC autocomplete
 * ===========================================
 * Progressive enhancement of GeneWeb's <input list="datalist_xxx"> fields,
 * and of its one-line <textarea list="datalist_xxx"> fields, which a native
 * datalist does not serve.
 * When the RPC search server (rpc_server / service.ml) is reachable, each
 * field gets a three-column dropdown fed over a WebSocket; otherwise the
 * page is left untouched and the native datalists keep working.
 *
 * Server protocol (JSON-RPC 2.0, positional params):
 *   info   ()                      → [[index_name, count], ...]
 *   lookup (index, query, size)    → [string, ...]   (flat, may contain duplicates)
 * Index names are the dictionary file basenames, e.g. "roglo_fnames". An entry
 * may be followed by a tab and the number of its records in the base (places):
 * the most used come first, and this number is shown at their end.
 *
 * Results are split client-side into three columns:
 *   prefix   : the entry starts with the query
 *   internal : the entry contains the query, or all its words, elsewhere
 *   fuzzy    : everything else (approximate matches)
 * Matching ignores case and diacritics; ligatures read as two letters,
 * hyphens and apostrophes as spaces, as in the index of the server.
 *
 * ---------------------------------------------------------------------------
 * Usage from a GeneWeb template (self-configuring):
 *
 *   <script src=".../autocomplete.js"
 *     data-rpc="/search"            path behind the proxy, host[:port]/path,
 *                                   or a full ws:// / wss:// URL
 *     data-base="roglo"             index names become <base>_<type>
 *     data-debug="1"></script>      optional: console tracing
 *
 * The texts are in English; window.AC_TRANSLATIONS (labels, hints,
 * result, results), set by the page, translates them in every mode.
 *
 * Adapters, by datalist id, change what a field searches (window.AC_ADAPTERS,
 * or the adapters option of init):
 *   term(input)         the part of the value searched and completed
 *   context(input)      words added to the search, e.g. from another field;
 *                       the field then searches from its first letter,
 *                       and with an empty term searches them alone
 *   below(input)        element the dropdown opens under (default: input)
 *   pick(input, value)  set the value chosen (default: replaces the value)
 *   suggest(term, input)  entries { value, match, note } listed besides those
 *                       of the index: match, when set, is the text sorting it
 *                       in the columns, and note is shown after it
 *   mark(value, input)  the value gets a tick, and comes first in its column
 *   note(value)         text shown after an entry
 *   detail(value)       text of a few lines shown in the footer for the entry
 *                       selected
 *   autocomplete        "off": the browser does not list the values typed
 *                       before under the dropdown
 *
 * Fallback hook for when the server is unreachable or goes away:
 *
 *   GenewebAutocomplete.onUnavailable(() => populateDatalists());
 *
 * Programmatic use (e.g. the standalone demo page):
 *
 *   await GenewebAutocomplete.init({ rpcUrl, indexMap: { list_fn: 'HenriT_fnames' } });
 *
 * All static styling lives in autocomplete.css.
 */
;(function (root) {
  'use strict';

  // ==========================================================================
  // Configuration
  // ==========================================================================

  const DEFAULTS = {
    rpcUrl: 'ws://127.0.0.1:8080/search',
    // Index names are <base>_<suffix>, suffix = datalist id without "datalist_"
    base: '',
    // Explicit datalist id → index name; takes precedence over `base`
    indexMap: {},
    // Datalist id → adapter of the fields using it (see above)
    adapters: {},
    // Local mode, instead of the RPC server: index name → Promise of its lines
    load: null,
    inputSelector: 'input[list], textarea[list]',
    minChars: 2,
    debounceMs: 250,
    maxResults: 90,
    connectTimeout: 1500,
    requestTimeout: 5000,
    maxReconnect: 1,
    // The address autofill of browsers ignores "off" but not this token; they
    // still list the values typed before
    autocompleteToken: 'one-time-code',
    labels: { prefix: 'starts with', internal: 'contains', fuzzy: 'approximate' },
    hints: { navigate: 'navigate', page: 'scroll', select: 'select', close: 'close' },
    result: 'result',
    results: 'results',
    onSelect: null,
    debug: false
  };

  // Column definitions: order matters, the first test that passes wins.
  // Tests receive the folded entry and query, and the words of the query.
  const COLUMNS = [
    // A place with a subplace starts with it: "[rue du Port] - Granville"
    { key: 'prefix',   test: (entry, q) => entry.startsWith(q) || entry.startsWith('[' + q) },
    { key: 'internal', test: (entry, q, words) => hasWords(entry, words) },
    { key: 'fuzzy',    test: () => true }
  ];

  const DROPDOWN_ID = 'gw-ac-dropdown';
  const LIST_MAX = 350;   // preferred list height (px)
  const LIST_MIN = 120;   // never shrink lists below this
  const EDGE = 8;         // gap kept from the window edges
  const COL_WIDTH = 280;  // minimum width of a column (px)

  // ==========================================================================
  // Utilities
  // ==========================================================================

  const COMBINING = /[\u0300-\u036f]/g;
  // Letters that NFD leaves whole, read as in the index of the server (Unidecode)
  const WHOLE = { œ: 'oe', æ: 'ae', ß: 'ss', ø: 'o', ł: 'l', đ: 'd' };
  // Spaces, apostrophes and hyphens, whatever their typography
  const SEPARATOR = /[\s'\u02bb\u02bc\u2010-\u2015\u2018\u2019-]/g;

  /** Comparison form: "Éric" → "eric", "L’Haÿ-les-Roses" → "l hay les roses". */
  function fold(s) {
    return s.normalize('NFD').replace(COMBINING, '').toLowerCase()
      .replace(/[œæßøłđ]/g, c => WHOLE[c]).replace(SEPARATOR, ' ');
  }

  /** The words of a folded query. */
  function wordsOf(q) {
    return q.split(' ').filter(Boolean);
  }

  /** A folded entry holds every word, in any order. */
  function hasWords(entry, words) {
    return words.length > 0 && words.every(w => entry.includes(w));
  }

  /**
   * Fold a string and keep, for each code unit of the result, the index of
   * the original character it came from. Needed because folding can change
   * the length ("Œ" → "oe", decomposed input, …), so positions found in the
   * folded string cannot be used directly on the original.
   */
  function foldWithMap(text) {
    let folded = '';
    const map = [];
    for (let i = 0; i < text.length; ) {
      const ch = String.fromCodePoint(text.codePointAt(i));
      const f = fold(ch);
      for (let k = 0; k < f.length; k++) map.push(i);
      folded += f;
      i += ch.length;
    }
    map.push(text.length);
    return { folded, map };
  }

  /** The entry of a line of an index, and the number of its records if any. */
  function entryOf(line) {
    const [value, records] = line.split('\t');
    return { value, records: +records || 0 };
  }

  /**
   * Deduplicate a flat result list and split it into COLUMNS, the entries of
   * the adapter answering the query by another text (match) before the values
   * marked, and these before the others.
   */
  function classify(values, query, marked = () => false, extra = new Map()) {
    const q = fold(query);
    const rank = new Map([...values, ...extra.keys()].filter(v => typeof v === 'string')
      .map(v => [v, extra.get(v)?.match ? 0 : marked(v) ? 1 : 2]));
    values = [...rank.keys()].sort((a, b) => rank.get(a) - rank.get(b));
    const words = wordsOf(q);
    const cols = COLUMNS.map(() => []);
    for (const v of values) {
      const f = fold(extra.get(v)?.match || v);
      cols[COLUMNS.findIndex(c => c.test(f, q, words))].push(v);
    }
    return cols;
  }

  /** Text with the matched part wrapped in <span class="gw-ac-match">. */
  function highlight(text, query) {
    const frag = document.createDocumentFragment();
    const q = fold(query);
    const { folded, map } = foldWithMap(text);
    const at = q ? folded.indexOf(q) : -1;
    if (at < 0) {
      frag.append(text);
      return frag;
    }
    let last = at + q.length;
    while (map[last] === map[last - 1]) last++;   // a ligature is marked whole
    const start = map[at];
    const end = map[last];
    const mark = el('span', 'gw-ac-match', text.slice(start, end));
    frag.append(text.slice(0, start), mark, text.slice(end));
    return frag;
  }

  /**
   * Build the WebSocket URL from a template setting:
   *   "ws://…" / "wss://…"  → used as is
   *   "/search"             → same host as the page (behind a proxy)
   *   "host:port/search"    → that host
   * The scheme follows the page: wss on https (required), ws on http.
   */
  function buildUrl(cfg) {
    if (!cfg) return DEFAULTS.rpcUrl;
    if (/^wss?:\/\//i.test(cfg)) return cfg;
    const scheme = location.protocol === 'https:' ? 'wss://' : 'ws://';
    return scheme + (cfg.charAt(0) === '/' ? location.host + cfg : cfg);
  }

  function el(tag, className, text) {
    const e = document.createElement(tag);
    if (className) e.className = className;
    if (text != null) e.textContent = text;
    return e;
  }

  function sleep(ms) {
    return new Promise(r => setTimeout(r, ms));
  }

  function makeLog(enabled, tag) {
    return enabled ? (...args) => console.log(tag, ...args) : () => {};
  }

  // ==========================================================================
  // RPC client (JSON-RPC 2.0 over WebSocket)
  // ==========================================================================

  class RpcClient {
    constructor(url, opts, log) {
      this.url = url;
      this.opts = opts;
      this.log = log;
      this.ws = null;
      this.nextId = 0;
      this.pending = new Map();
      this.onclose = null;
      this._connecting = null;
    }

    get connected() {
      return !!this.ws && this.ws.readyState === WebSocket.OPEN;
    }

    /** Open the connection; concurrent callers share one attempt. */
    connect() {
      if (this.connected) return Promise.resolve();
      if (this._connecting) return this._connecting;

      this._connecting = new Promise((resolve, reject) => {
        let ws;
        try {
          ws = new WebSocket(this.url);
        } catch (e) {
          reject(e);
          return;
        }
        const timer = setTimeout(() => {
          ws.close();
          reject(new Error('connection timeout'));
        }, this.opts.connectTimeout);

        ws.onopen = () => {
          clearTimeout(timer);
          this.ws = ws;
          this.log('connected to', this.url);
          resolve();
        };
        ws.onerror = () => {
          clearTimeout(timer);
          reject(new Error('connection error'));
        };
        ws.onclose = () => {
          clearTimeout(timer);
          if (this.ws === ws) this._closed();
          else reject(new Error('connection closed'));
        };
        ws.onmessage = ev => this._receive(ev.data);
      }).finally(() => { this._connecting = null; });

      return this._connecting;
    }

    disconnect() {
      const ws = this.ws;
      this.ws = null;
      this.onclose = null;
      this._rejectPending('disconnected');
      if (ws) ws.close();
    }

    _closed() {
      this.ws = null;
      this._rejectPending('connection closed');
      this.log('connection closed');
      if (this.onclose) this.onclose();
    }

    _rejectPending(reason) {
      for (const p of this.pending.values()) {
        clearTimeout(p.timer);
        p.reject(new Error(reason));
      }
      this.pending.clear();
    }

    _receive(data) {
      let msg;
      try {
        msg = JSON.parse(data);
      } catch (e) {
        this.log('invalid JSON from server', e);
        return;
      }
      const p = this.pending.get(msg.id);
      if (!p) return;
      this.pending.delete(msg.id);
      clearTimeout(p.timer);
      if (msg.error) p.reject(new Error(msg.error.message || 'RPC error'));
      else p.resolve(msg.result);
    }

    /** Positional params: the OCaml side consumes an ordered JSON list. */
    call(method, params) {
      if (!this.connected) return Promise.reject(new Error('not connected'));
      const id = ++this.nextId;
      return new Promise((resolve, reject) => {
        const timer = setTimeout(() => {
          this.pending.delete(id);
          reject(new Error(method + ': timeout'));
        }, this.opts.requestTimeout);
        this.pending.set(id, { resolve, reject, timer });
        this.ws.send(JSON.stringify({ jsonrpc: '2.0', id, method, params }));
      });
    }

    async lookup(index, query, size) {
      const r = await this.call('lookup', [index, query, size]);
      return Array.isArray(r) ? r : [];
    }

    async info() {
      const r = await this.call('info', []);
      if (!Array.isArray(r)) return [];
      return r.map(p => Array.isArray(p)
        ? { name: p[0], count: p[1] }
        : { name: p.name || '', count: p.count || 0 });
    }
  }

  // ==========================================================================
  // Local client: the RpcClient interface over lists loaded in the page
  // ==========================================================================

  class LocalClient {
    /** load(index) resolves to the lines of that index. */
    constructor(load) {
      this.load = load;
      this.lists = new Map();   // index → Promise of [{ line, folded, records }]
      this.onclose = null;
    }

    get connected() { return true; }
    connect() { return Promise.resolve(); }
    disconnect() {}
    info() { return Promise.resolve([]); }

    /** Entries starting with the query, then entries containing its words. */
    async lookup(index, query, size) {
      if (!this.lists.has(index)) {
        this.lists.set(index, Promise.resolve(this.load(index))
          .then(lines => lines.map(line => {
            const { value, records } = entryOf(line);
            return { line, folded: fold(value), records };
          }).sort((a, b) => b.records - a.records)));
      }
      const q = fold(query);
      const words = wordsOf(q);
      if (!words.length) return [];
      const prefix = [], internal = [];
      for (const e of await this.lists.get(index)) {
        if (e.folded.startsWith(q)) { if (prefix.length < size) prefix.push(e.line); }
        else if (internal.length < size && hasWords(e.folded, words)) internal.push(e.line);
      }
      return prefix.concat(internal);
    }
  }

  // ==========================================================================
  // Dropdown — a single instance shared by all fields
  // ==========================================================================

  class Dropdown {
    constructor(opts) {
      this.field = null;
      this.cols = [];
      this.sel = { col: 0, row: -1 };

      this.el = el('div', 'gw-ac-dropdown');
      this.el.id = DROPDOWN_ID;
      this.el.hidden = true;
      // Local mode has no approximate matches: its column is hidden
      this.el.classList.toggle('gw-ac-local', !!opts.load);
      this.minWidth = COL_WIDTH * (COLUMNS.length - (opts.load ? 1 : 0));

      const grid = el('div', 'gw-ac-grid');
      COLUMNS.forEach(c => {
        const label = opts.labels[c.key] || c.key;
        const col = el('div', 'gw-ac-col gw-ac-col-' + c.key);
        const header = el('div', 'gw-ac-col-header');
        const count = el('span', 'gw-ac-count', '0');
        header.append(el('span', 'gw-ac-col-label', label), count);
        const list = el('ul', 'gw-ac-items');
        list.setAttribute('role', 'listbox');
        list.setAttribute('aria-label', label);
        col.append(header, list);
        grid.append(col);
        this.cols.push({ count, list, values: [] });
      });

      const hints = el('span', 'gw-ac-hints');
      [['↑↓←→', opts.hints.navigate], ['PgUp PgDn', opts.hints.page],
       ['Enter', opts.hints.select], ['Esc', opts.hints.close]].forEach(([key, text]) => {
        const hint = el('span', 'gw-ac-hint');
        hint.append(el('kbd', null, key), ' ' + text);
        hints.append(hint);
      });
      // The details of the entry selected, on a line of their own
      this.info = el('div', 'gw-ac-info');
      this.total = el('span', 'gw-ac-total');
      const keys = el('div', 'gw-ac-keys');
      keys.append(hints, this.total);
      const footer = el('div', 'gw-ac-footer');
      footer.append(this.info, keys);

      this.el.append(grid, footer);
      document.body.append(this.el);
      this.resultLabel = n => n + ' ' + (n > 1 ? opts.results : opts.result);

      // Keep focus in the input when the dropdown is clicked, so the
      // input's blur handler can close the dropdown on any other click.
      this._onMouseDown = e => e.preventDefault();
      this._onClick = e => {
        const item = e.target.closest('.gw-ac-item');
        if (item && this.field) this.field.select(item.dataset.value);
      };
      // Only a move of the mouse selects an entry, not the menu opening or
      // scrolling under a still one, which some browsers tell as a move too
      this._onMouseMove = e => {
        const at = e.screenX + ',' + e.screenY;
        const still = !this.pointer || this.pointer === at;
        this.pointer = at;
        const item = !still && e.target.closest('.gw-ac-item');
        if (!item || item.classList.contains('gw-ac-selected')) return;
        this._mark(+item.dataset.col, +item.dataset.row);
        this.byKeyboard = false;
      };
      this._onViewport = e => {
        if (e && e.target instanceof Node && this.el.contains(e.target)) return;
        if (this.isOpen) this.position();
      };
      this.el.addEventListener('mousedown', this._onMouseDown);
      this.el.addEventListener('click', this._onClick);
      this.el.addEventListener('mousemove', this._onMouseMove);
      window.addEventListener('scroll', this._onViewport, true);
      window.addEventListener('resize', this._onViewport);
    }

    get isOpen() {
      return !this.el.hidden;
    }

    isFor(field) {
      return this.isOpen && this.field === field;
    }

    hasSelection() {
      return this.sel.row >= 0;
    }

    selectedValue() {
      const c = this.cols[this.sel.col];
      return this.sel.row >= 0 && c ? c.values[this.sel.row] : undefined;
    }

    show(field, columns, query) {
      if (this.field && this.field !== field) this._setExpanded(false);
      this.field = field;
      this._render(columns, query);
      this.el.hidden = false;
      this._setExpanded(true);
      this.position();
    }

    hide() {
      if (this.el.hidden) return;
      this.el.hidden = true;
      this.width = 0;
      this._setExpanded(false);
      this.sel = { col: 0, row: -1 };
    }

    /** Move the keyboard selection; dx changes column, dy changes row. */
    move(dx, dy) {
      const lens = this.cols.map(c => c.values.length);
      let { col, row } = this.sel;
      if (row < 0) {
        if (!lens[col]) col = lens.findIndex(n => n > 0);
        if (col < 0) return;
        row = dy < 0 ? lens[col] - 1 : 0;
      } else if (dx) {
        let c = col;
        do { c += dx; } while (c >= 0 && c < lens.length && !lens[c]);
        if (c < 0 || c >= lens.length) return;
        col = c;
        row = Math.min(row, lens[c] - 1);
      } else {
        row = Math.max(0, Math.min(lens[col] - 1, row + dy));
      }
      this.pointer = null;
      this._mark(col, row);
      this.byKeyboard = true;
    }

    /** Rows visible in the tallest list, minus one kept for context. */
    pageSize() {
      const item = this.el.querySelector('.gw-ac-item');
      if (!item) return 1;
      const h = Math.max(...this.cols.map(c => c.list.clientHeight));
      return Math.max(1, Math.floor(h / item.offsetHeight) - 1);
    }

    /**
     * Place the dropdown under the input, or above it when there is more
     * room there, clamp it horizontally to the window, and cap the list
     * heights to the available space (lists scroll internally).
     */
    position() {
      const input = this.field && this.field.input;
      if (!input) return;
      const r = input.getBoundingClientRect();
      const adapter = this.field.adapter;
      const b = adapter.below ? adapter.below(input).getBoundingClientRect() : r;
      const vw = document.documentElement.clientWidth;
      const vh = document.documentElement.clientHeight;

      if (r.bottom < 0 || r.top > vh) {   // input scrolled out of view
        this.hide();
        return;
      }

      const s = this.el.style;
      // As wide as its entries, and no narrower while the text is typed
      const max = vw - 2 * EDGE;
      s.width = 'max-content';
      s.maxWidth = max + 'px';
      s.minWidth = Math.min(Math.max(r.width, this.minWidth, this.width || 0), max) + 'px';

      // Measure at the preferred size, then fit to the space available
      this.cols.forEach(c => { c.list.style.maxHeight = LIST_MAX + 'px'; });
      const listH = Math.max(...this.cols.map(c => c.list.offsetHeight));
      const chrome = this.el.offsetHeight - listH;   // headers, footer, borders

      const below = vh - b.bottom - EDGE;
      const above = r.top - EDGE;
      const up = below < listH + chrome && above > below;
      const cap = Math.max(LIST_MIN, Math.min(LIST_MAX, (up ? above : below) - chrome));
      this.cols.forEach(c => { c.list.style.maxHeight = cap + 'px'; });

      this.el.classList.toggle('gw-ac-above', up);
      if (up) {
        s.top = 'auto';
        s.bottom = (vh - r.top) + 'px';
      } else {
        s.bottom = 'auto';
        s.top = b.bottom + 'px';
      }

      // Once the lists are capped: their scrollbars count in the width
      const width = this.width = this.el.offsetWidth;
      s.left = Math.max(EDGE, Math.min(r.left, vw - width - EDGE)) + 'px';
    }

    destroy() {
      window.removeEventListener('scroll', this._onViewport, true);
      window.removeEventListener('resize', this._onViewport);
      this.el.remove();
      this.field = null;
    }

    _render(columns, query) {
      const { adapter, extra, records } = this.field;
      const lang = document.documentElement.lang || undefined;
      let total = 0;
      columns.forEach((values, ci) => {
        const c = this.cols[ci];
        c.values = values;
        c.count.textContent = values.length;
        total += values.length;
        if (!values.length) {
          c.list.replaceChildren(el('li', 'gw-ac-empty', '—'));
          return;
        }
        const frag = document.createDocumentFragment();
        const counted = values.some(v => records.get(v));
        values.forEach((v, ri) => {
          const li = el('li', 'gw-ac-item');
          li.id = 'gw-ac-opt-' + ci + '-' + ri;
          li.setAttribute('role', 'option');
          li.dataset.value = v;
          li.dataset.col = ci;
          li.dataset.row = ri;
          li.classList.toggle('gw-ac-marked', this.field.marked(v));
          li.title = v;
          const name = el('span', 'gw-ac-name');
          name.append(highlight(v, query));
          li.append(name);
          const note = [extra.get(v)?.note, adapter.note?.(v)].filter(Boolean).join(' · ');
          if (note) li.append(el('span', 'gw-ac-note', note));
          if (counted) li.append(el('span', 'gw-ac-records', records.get(v)?.toLocaleString(lang)));
          frag.append(li);
        });
        c.list.replaceChildren(frag);
      });
      this.total.textContent = this.resultLabel(total);
      this.info.hidden = !adapter.detail;
      this.info.textContent = '';
      this.sel = { col: 0, row: -1 };
      this.pointer = null;
    }

    _mark(col, row) {
      const old = this.el.querySelector('.gw-ac-selected');
      if (old) old.classList.remove('gw-ac-selected');
      this.sel = { col, row };
      const li = this.cols[col] && this.cols[col].list.children[row];
      if (!li || !li.classList.contains('gw-ac-item')) return;
      li.classList.add('gw-ac-selected');
      if (li.scrollIntoView) li.scrollIntoView({ block: 'nearest' });
      if (!this.field) return;
      this.field.input.setAttribute('aria-activedescendant', li.id);
      this.info.textContent = this.field.adapter.detail?.(li.dataset.value) ?? '';
    }

    _setExpanded(open) {
      if (!this.field) return;
      const input = this.field.input;
      input.setAttribute('aria-expanded', open ? 'true' : 'false');
      if (!open) input.removeAttribute('aria-activedescendant');
    }
  }

  // ==========================================================================
  // Field — one per enhanced input
  // ==========================================================================

  class Field {
    constructor(input, indexName, mgr) {
      this.input = input;
      this.indexName = indexName;
      this.mgr = mgr;
      this.datalistId = input.getAttribute('list');
      this.adapter = mgr.opts.adapters[this.datalistId] || {};
      this.cols = COLUMNS.map(() => []);
      this.extra = new Map();     // entries of the adapter, by value
      this.records = new Map();   // number of records, by value, 0 if unknown
      this.query = '';
      this.seq = 0;
      this.timer = null;
      this.selecting = false;
      this._saved = {
        autocomplete: input.getAttribute('autocomplete'),
        role: input.getAttribute('role')
      };

      // Disable the native datalist (restored by destroy)
      input.removeAttribute('list');
      if (this.datalistId) input.dataset.gwAcList = this.datalistId;
      input.setAttribute('autocomplete', this.adapter.autocomplete || mgr.opts.autocompleteToken);
      input.setAttribute('role', 'combobox');
      input.setAttribute('aria-autocomplete', 'list');
      input.setAttribute('aria-expanded', 'false');
      input.setAttribute('aria-controls', DROPDOWN_ID);

      this._handlers = {
        input:   () => this._onInput(),
        focus:   () => this._onFocus(),
        click:   () => this._onClick(),
        blur:    () => { if (mgr.dropdown && mgr.dropdown.isFor(this)) mgr.dropdown.hide(); },
        keydown: e => this._onKeyDown(e)
      };
      for (const [ev, fn] of Object.entries(this._handlers)) input.addEventListener(ev, fn);
    }

    hasResults() {
      return this.cols.some(c => c.length > 0);
    }

    /** The adapter gives a tick to a value. */
    marked(value) {
      return !!this.adapter.mark?.(value, this.input);
    }

    /** The text searched: the value, or the part of it the adapter names. */
    _term() {
      return (this.adapter.term ? this.adapter.term(this.input) : this.input.value).trim();
    }

    _context() {
      return this.adapter.context ? this.adapter.context(this.input).trim() : '';
    }

    _searchable(term) {
      return term.length >= this.mgr.opts.minChars || this._context() !== '';
    }

    async search(query) {
      const seq = ++this.seq;
      const context = this._context();
      let lines;
      try {
        lines = await this.mgr.lookup(this.indexName, context ? `${query} ${context}`.trim() : query);
      } catch (err) {
        if (seq === this.seq && this.mgr.state !== 'unavailable') {
          console.warn('[GW-AC] search failed for', this.indexName, '-', err.message);
        }
        return;
      }
      // Ignore replies to an older query, or for text that has changed since
      if (seq !== this.seq || this._term() !== query) return;

      this.extra = new Map((this.adapter.suggest?.(query, this.input) || []).map(e => [e.value, e]));
      this.records = new Map(lines.map(entryOf).map(e => [e.value, e.records]));
      this.cols = classify([...this.records.keys()], query, v => this.marked(v), this.extra);
      this.query = query;
      const dd = this.mgr.dropdown;
      if (!dd) return;
      if (this.hasResults() && document.activeElement === this.input) dd.show(this, this.cols, query);
      else if (dd.isFor(this)) dd.hide();
    }

    select(value) {
      clearTimeout(this.timer);
      this.seq++;                                   // drop any reply still in flight
      if (this.adapter.pick) this.adapter.pick(this.input, value);
      else this.input.value = value;
      this.cols = COLUMNS.map(() => []);
      if (this.mgr.dropdown) this.mgr.dropdown.hide();

      // Notify other scripts; our own input handler ignores these events
      this.selecting = true;
      try {
        this.input.dispatchEvent(new Event('input', { bubbles: true }));
        this.input.dispatchEvent(new Event('change', { bubbles: true }));
      } finally {
        this.selecting = false;
      }
      const cb = this.mgr.opts.onSelect;
      if (typeof cb === 'function') cb(value, this.indexName, this.input);
    }

    destroy() {
      clearTimeout(this.timer);
      this.seq++;
      for (const [ev, fn] of Object.entries(this._handlers)) this.input.removeEventListener(ev, fn);
      const input = this.input;
      if (this.datalistId) {
        input.setAttribute('list', this.datalistId);
        delete input.dataset.gwAcList;
      }
      restoreAttr(input, 'autocomplete', this._saved.autocomplete);
      restoreAttr(input, 'role', this._saved.role);
      ['aria-autocomplete', 'aria-expanded', 'aria-controls', 'aria-activedescendant']
        .forEach(a => input.removeAttribute(a));
    }

    _onInput() {
      if (this.selecting) return;
      const q = this._term();
      clearTimeout(this.timer);
      if (!this._searchable(q)) {
        this.seq++;
        this.cols = COLUMNS.map(() => []);
        const dd = this.mgr.dropdown;
        if (dd && dd.isFor(this)) dd.hide();
        return;
      }
      this.timer = setTimeout(() => this.search(q), this.mgr.opts.debounceMs);
    }

    _onFocus() {
      const dd = this.mgr.dropdown;
      const q = this._term();
      // the context may have changed meanwhile
      if (this.adapter.context) {
        if (this._searchable(q)) this.search(q);
      } else if (dd && this.hasResults() && q === this.query) {
        dd.show(this, this.cols, this.query);
      }
    }

    /** A click in a filled field lists the entries, as a native datalist. */
    _onClick() {
      const dd = this.mgr.dropdown;
      const q = this._term();
      if (dd && !dd.isFor(this) && this._searchable(q)) this.search(q);
    }

    _onKeyDown(e) {
      const dd = this.mgr.dropdown;
      if (!dd) return;

      if (!dd.isFor(this)) {
        const q = this._term();
        if (e.key === 'ArrowDown' && this._searchable(q)) {
          e.preventDefault();
          if (this.hasResults() && q === this.query) dd.show(this, this.cols, q);
          else this.search(q);
        }
        return;
      }

      switch (e.key) {
        case 'ArrowDown':
          e.preventDefault();
          dd.move(0, 1);
          break;
        case 'ArrowUp':
          e.preventDefault();
          dd.move(0, -1);
          break;
        case 'PageDown':
        case 'PageUp':
          e.preventDefault();
          dd.move(0, (e.key === 'PageDown' ? 1 : -1) * dd.pageSize());
          break;
        case 'ArrowRight':
        case 'ArrowLeft':
          // Without a selection, arrows keep moving the caret
          if (dd.hasSelection()) {
            e.preventDefault();
            dd.move(e.key === 'ArrowRight' ? 1 : -1, 0);
          }
          break;
        case 'Enter': {
          const v = dd.selectedValue();
          if (v !== undefined) {
            e.preventDefault();          // also suppresses keypress → no submit
            this.select(v);
          } else {
            dd.hide();                   // let the form submit normally
          }
          break;
        }
        case 'Tab': {
          // leaving the field does not take the entry under the mouse
          const v = dd.byKeyboard ? dd.selectedValue() : undefined;
          if (v !== undefined) this.select(v);   // focus still moves on
          else dd.hide();
          break;
        }
        case 'Escape':
          e.preventDefault();
          dd.hide();
          break;
      }
    }
  }

  function restoreAttr(node, name, value) {
    if (value == null) node.removeAttribute(name);
    else node.setAttribute(name, value);
  }

  // ==========================================================================
  // Public API
  // ==========================================================================

  class GenewebAutocomplete {
    constructor() {
      this.opts = Object.assign({}, DEFAULTS);
      this.state = 'idle';     // idle | connecting | ready | disconnected | unavailable
      this.rpc = null;
      this.dropdown = null;
      this.widgets = [];
      this.serverIndexes = [];
      this.log = () => {};
      this._initPromise = null;
      this._unavailableCallbacks = [];
    }

    /**
     * Connect, discover the server's indexes and enhance matching inputs.
     * Resolves to true on success, false if the server is unreachable
     * (the page is then left untouched). Safe to call more than once.
     */
    init(userOpts) {
      if (!this._initPromise) this._initPromise = this._init(userOpts || {});
      return this._initPromise;
    }

    /** Enhance one input, e.g. added to the page after init. An input whose
        index the server does not load is left native (null). */
    enhance(input, indexName) {
      if (this.state !== 'ready' && this.state !== 'disconnected') return null;
      if (this.widgets.some(w => w.input === input)) return null;
      const id = input.getAttribute('list');
      const wanted = indexName || this._indexFor(id);
      const index = wanted && this._resolveIndex(wanted);
      if (!index) {
        this.log('no index for list="' + id + '", field left native');
        return null;
      }
      const field = new Field(input, index, this);
      this.widgets.push(field);
      return field;
    }

    /** Run cb if/when autocompletion becomes unavailable (at most once). */
    onUnavailable(cb) {
      if (this.state === 'unavailable') cb();
      else this._unavailableCallbacks.push(cb);
    }

    /** Remove all widgets, restore the native datalists, disconnect. */
    destroy() {
      this._teardown();
      this.state = 'idle';
      this.serverIndexes = [];
      this._initPromise = null;
    }

    isConnected() {
      return !!(this.rpc && this.rpc.connected);
    }

    /** Search one index, reconnecting once if the connection was lost. */
    async lookup(index, query) {
      if (!this.isConnected()) {
        if (this.state === 'unavailable' || !this.rpc) throw new Error('unavailable');
        if (!(await this._connect(1))) {
          this._fail();
          throw new Error('unavailable');
        }
        this.state = 'ready';
      }
      return this.rpc.lookup(index, query, this.opts.maxResults);
    }

    async _init(userOpts) {
      const tr = root.AC_TRANSLATIONS || {};
      const o = this.opts = Object.assign({}, DEFAULTS, tr, userOpts, {
        labels: Object.assign({}, DEFAULTS.labels, tr.labels, userOpts.labels),
        hints: Object.assign({}, DEFAULTS.hints, tr.hints, userOpts.hints),
        indexMap: Object.assign({}, userOpts.indexMap),
        adapters: Object.assign({}, root.AC_ADAPTERS, userOpts.adapters)
      });
      this.log = makeLog(o.debug, '[GW-AC]');
      this.log('init', o);

      this.state = 'connecting';
      this.rpc = o.load ? new LocalClient(o.load) : new RpcClient(o.rpcUrl, o, this.log);
      this.rpc.onclose = () => {
        if (this.state === 'ready') {
          this.state = 'disconnected';
          this.log('connection lost, will reconnect on next search');
        }
      };

      if (!(await this._connect(o.maxReconnect))) {
        this._fail();
        return false;
      }

      try {
        this.serverIndexes = await this.rpc.info();
      } catch (e) {
        this.log('info failed:', e.message);
        this.serverIndexes = [];
      }
      this.log('server indexes:', this.serverIndexes);

      this.state = 'ready';
      this.dropdown = new Dropdown(o);
      document.querySelectorAll(o.inputSelector).forEach(input => this.enhance(input));
      this.log(this.widgets.length + ' fields enhanced');
      return true;
    }

    async _connect(attempts) {
      for (let i = 1; i <= attempts; i++) {
        try {
          await this.rpc.connect();
          return true;
        } catch (e) {
          this.log('connection attempt ' + i + ' failed:', e.message);
          if (i < attempts) await sleep(1000);
        }
      }
      return false;
    }

    /** Map an index name to the server's: exact, or with a file extension
        ("HenriT_fnames" → "HenriT_fnames.cache"); null if the server does
        not load it, kept as is without the server's list (local mode). */
    _resolveIndex(index) {
      const names = this.serverIndexes.map(i => i.name);
      if (!names.length || names.includes(index)) return index;
      return names.find(n => n.startsWith(index + '.')) || null;
    }

    _indexFor(datalistId) {
      if (!datalistId) return null;
      if (this.opts.indexMap[datalistId]) return this.opts.indexMap[datalistId];
      if (this.opts.base) return this.opts.base + '_' + datalistId.replace(/^datalist_/, '');
      return null;
    }

    _fail() {
      if (this.state === 'unavailable') return;
      console.info('[GeneWeb Autocomplete] RPC server unavailable at ' + this.opts.rpcUrl +
                   '; native datalists are used.');
      this._teardown();
      this.state = 'unavailable';
      const callbacks = this._unavailableCallbacks;
      this._unavailableCallbacks = [];
      callbacks.forEach(cb => {
        try { cb(); } catch (e) { console.error(e); }
      });
      document.dispatchEvent(new CustomEvent('gw-ac:unavailable'));
    }

    _teardown() {
      this.widgets.forEach(w => w.destroy());
      this.widgets = [];
      if (this.dropdown) {
        this.dropdown.destroy();
        this.dropdown = null;
      }
      if (this.rpc) {
        this.rpc.disconnect();
        this.rpc = null;
      }
    }
  }

  // ==========================================================================
  // Export and self-configuration from the <script> tag
  // ==========================================================================

  const script = document.currentScript;     // only valid during this first run
  const api = new GenewebAutocomplete();
  api.util = { fold, classify, buildUrl };   // handy from the console
  root.GenewebAutocomplete = api;

  if (script && script.dataset.rpc !== undefined) {
    const d = script.dataset;
    const start = () => api.init({
      rpcUrl: buildUrl(d.rpc),
      base: d.base || '',
      inputSelector: d.selector
        || 'input[list^="datalist_"], textarea[list^="datalist_"]',
      debug: !!d.debug
    });
    if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start);
    else start();
  }

})(typeof window !== 'undefined' ? window : this);
