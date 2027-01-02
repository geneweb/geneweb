/**
 * upd_form.js — behaviour of the update forms updind.txt and updfam.txt.
 *
 * Rows: a row kind (witness, event, title...) has lists [data-<list>] of
 * rows [data-<kind>] (their number) and the buttons [data-<kind>-add],
 * [data-<kind>-up], [data-<kind>-down] and [data-<kind>-del] of the row_*
 * macros (upd_utils.txt). An add button inserts after its row, else at the
 * end of the list of its event or section, at its head for a witness. A new
 * row is cloned from <template id="tpl_<kind>">, its fields renamed after its
 * number. On submit, the rows are renumbered in page order, from the base the
 * server reads them from up to the first missing number.
 *
 * Sections (card_header) collapse to a one-line summary, remembered per form
 * in the browser. Fields: number and sex of a person (sex_occ), link or
 * create mode (person_row), event types, death and burial types, dates and
 * their calendars, Enter submitting from a one-line field (data-enter-submit).
 * Keys by physical position: ROW_KEYS in the number field of a witness, a
 * child or a related person, ALT_KEYS in the whole form.
 */
;(function () {
  'use strict';

  const FORM = 'form#updind, form#updfam';
  // Events whose witnesses may be godparents.
  const GODP = ['#bapt', '#ondo', '#cbap', '#chra'];
  // Types of the death sent without death event.
  const UNSET_DEATH = ['Auto', 'NotDead', 'DontKnowIfDead'];
  // Types of the death replaced by "died" once its event is filled.
  const VAGUE_DEATH = [...UNSET_DEATH, 'OfCourseDead'];
  const PEVENT_TYPE = 'select[id^="pevent_select"]';
  const EVENT_TYPE = `${PEVENT_TYPE}, select[id^="fevent_select"]`;
  const PERSON_MODE = 'select[id$="_p_selct"]';
  const SEX_SELECT = '.sex-occ > select';
  const DATE_FIELD = /^(.+)_(dd|mm|yyyy|orday|ormonth|oryear)$/;
  const FRENCH_MONTHS = { VD: 1, BR: 2, FM: 3, NI: 4, PL: 5, VT: 6, GE: 7, FL: 8, PR: 9, ME: 10, TH: 11, FT: 12, JC: 13 };
  const COLLAPSED = 'upd_form.collapsed';
  // Keys by physical position (KeyboardEvent.code, D E S Z on azerty, I P U É
  // on bépo) in the number field of a witness, a child or a related person:
  // focus on the next or previous row, row moved down or up.
  const ROW_KEYS = { KeyD: 'next', KeyE: 'prev', KeyS: 'down', KeyW: 'up' };
  const ROWS = '[data-witness], [data-child], [data-relation]';
  const NAME_FIELDS = 'input[name="first_name"], input[name="surname"], input[name$="_fn"], input[name$="_sn"]';
  // Text fields that are no data of a person: occurrence numbers and names
  // of custom events (their type).
  const NOT_DATA = /(^|_)occ$|^e\d+_name$/;
  // ASCII only, without letter, digit nor dot: Name.lower reduces it to
  // nothing; the other characters, a no-break space included, are kept.
  const BLANK_NAME = /^[\x00-\x2d\x2f\x3a-\x40\x5b-\x60\x7b-\x7f]*$/;
  const ROW_FIELDS = '[data-sex-occ], .person-occ';
  // Alt keys by physical position (Q J S D F L K M on azerty, A T U I E R S
  // N on bépo): child added, first name, place of the marriage or the birth,
  // place of the death, occupation, witness added to the marriage or the
  // birth, notes, sources.
  const ALT_KEYS = {
    KeyA: () => document.querySelector('[data-child-add]'),
    KeyJ: () => document.querySelector('#pa1_fn, #first_name'),
    KeyS: () => mainEvent()?.querySelector('input[name^="e_place"]'),
    KeyL: () => mainEvent()?.querySelector('[data-witness-add]'),
    KeyD: () => document.querySelector(
      '[data-event]:has([name^="e_name"][value="#deat"]) input[name^="e_place"]'),
    KeyF: () => document.getElementById('occu'),
    KeyK: () => document.getElementById('notes_comments'),
    Semicolon: () => document.querySelector('#psrc, #src')
  };
  const INSERT_POINT = 'upd_insert_point';

  // Number of the rows in the templates, but those of witnesses.
  const TOKEN = /(?<!\d)99999(?!\d)/g;
  const byToken = (v, list, n) => v.replace(TOKEN, n);

  const KINDS = {
    // Witnesses of event <list number>: fields e0_witn0* in the template;
    // the button of the event, above its witnesses, adds at their head.
    witness: {
      list: 'witnesses',
      head: true,
      listKey: list => list.dataset.witnesses,
      rename: (v, list, n) =>
        v.replace(/e0_witn0(?!\d)/g, `e${list.dataset.witnesses}_witn${n}`),
      added(list, row) {
        if (GODP.includes(list.dataset.evt)) {
          row.querySelector('option[value="godp"]')?.classList.remove('d-none');
        } else {
          evtTyped(list);
        }
      }
    },
    // Events, numbered in the whole form, the fixed ones of updind included.
    event: {
      list: 'events',
      field: /^(e_name|e_date|e_place|e_note|e_src)(\d+)(?!\d)/,
      all: true,
      number: list => next(list.closest('form').querySelectorAll('[data-event]'), 'event'),
      focus: row => row.querySelector('select'),
      added(list, row) {
        sortSelectOptions(row);
        const insert = row.querySelector('option[data-insert]');
        if (insert) insert.selected = true;
      }
    },
    title: {
      list: 'titles',
      field: /^(t_ident|t_place|t_name|t_nth|t_main_title|t_date_start|t_date_end)(\d+)(?!\d)/
    },
    relation: {
      list: 'relations',
      field: /^(r)(\d+)(?=_)/
    },
    // Strings of the lists qualifier, alias..., numbered from 0.
    item: {
      list: 'items',
      field: /^(qualifier|alias|first_name_alias|surname_alias)(\d+)$/,
      key: m => m[1],
      listKey: list => list.dataset.items,
      base: 0,
      tpl: list => list.dataset.items
    },
    child: {
      list: 'children',
      field: /^(ch)(\d+)(?!\d)/
    }
  };
  const ACTIONS = ['add', 'up', 'down', 'del'];
  const ACTION_BUTTON = Object.keys(KINDS)
    .flatMap(kind => ACTIONS.map(action => `[data-${kind}-${action}]`)).join(', ');
  const WITNESS_FIELD = /^e(\d+)_witn(\d+)(?!\d)/;

  const rows = (list, kind) => list.querySelectorAll(`:scope > [data-${kind}]`);
  const next = (els, kind) =>
    1 + Math.max(0, ...Array.from(els, el => +el.getAttribute('data-' + kind) || 0));
  const listOf = (k, btn) => btn.closest(`[data-${k.list}]`)
    || btn.closest('[data-event], .card')?.querySelector(`[data-${k.list}]`);

  /* ---- Rows ---- */

  /** Expands the collapsed section of an element. */
  function reveal(el) {
    const btn = el?.closest('.card')?.querySelector(':scope > .card-header [data-section]');
    if (btn?.getAttribute('aria-expanded') === 'false') setSection(btn, false);
  }

  /** Numbers the rows of a list, in their labels, the floating placeholders
   * repeating them and, from 2, the header of their section; the up and
   * down buttons of the first and last rows keep their place, invisible. */
  function relabel(list, kind) {
    const all = rows(list, kind);
    all.forEach((row, i) => {
      const num = row.querySelector(`[data-${kind}-num]`);
      if (num) {
        num.textContent = i + 1;
        const label = num.closest('label');
        if (label?.control?.classList.contains('placeholder-label')) {
          label.control.parentElement.querySelector('.floating-placeholder')
            ?.replaceChildren(label.textContent.trim());
        }
      }
      row.querySelector(`[data-${kind}-up]`)?.classList.toggle('invisible', i === 0);
      row.querySelector(`[data-${kind}-down]`)?.classList.toggle('invisible', i === all.length - 1);
    });
    const count = list.closest('.card')
      ?.querySelector(`:scope > .card-header:has([data-${kind}-add]) [data-section-count]`);
    if (count) count.textContent = all.length > 1 ? ` (${all.length})` : '';
  }

  /** Field behaviours bound at page load, for a row added later. */
  function bind(row) {
    row.querySelectorAll(PERSON_MODE).forEach(personMode);
    row.querySelectorAll(SEX_SELECT).forEach(sexPlaceholder);
    window.PersonPicker?.bindGroups(row);
    row.querySelectorAll('input[list], textarea[list]').forEach(input =>
      window.GenewebAutocomplete?.enhance(input));
    window.autosize?.(row.querySelectorAll('textarea'));
    window.setupFloatingPlaceholders?.(row);
    row.querySelectorAll('[data-bs-toggle="tooltip"]').forEach(el =>
      window.bootstrap?.Tooltip.getOrCreateInstance(el, { container: 'body', trigger: 'hover' }));
  }

  /** Adds a row of a kind from its add button, expanding its section. */
  function add(kind, btn, focus = true) {
    const k = KINDS[kind];
    const list = listOf(k, btn);
    const tpl = document.getElementById('tpl_' + (k.tpl ? k.tpl(list) : kind));
    if (!list || !tpl) return null;
    const n = k.number ? k.number(list) : next(rows(list, kind), kind);
    const rename = k.rename || byToken;
    const row = tpl.content.firstElementChild.cloneNode(true);
    [row, ...row.querySelectorAll('*')].forEach(el => {
      for (const a of el.attributes) {
        const v = rename(a.value, list, n);
        if (v !== a.value) a.value = v;
      }
    });
    row.setAttribute('data-' + kind, n);
    reveal(list);
    const at = btn.closest(`[data-${kind}]`);
    if (at) at.after(row);
    else if (k.head) list.prepend(row);
    else list.append(row);
    relabel(list, kind);
    k.added?.(list, row);
    bind(row);
    if (focus) (k.focus ? k.focus(row) : row.querySelector('input[type="text"]'))?.focus();
    return row;
  }

  /** Moves a row up or down, or removes it, keeping the focus nearby. */
  function act(kind, action, btn) {
    if (action === 'add') return add(kind, btn);
    const list = listOf(KINDS[kind], btn);
    const row = btn.closest(`[data-${kind}]`);
    if (!list || !row) return;
    if (action === 'del') {
      const target = row.nextElementSibling?.querySelector(`[data-${kind}-del]`)
        || list.parentElement.querySelector(`[data-${kind}-add]`);
      row.remove();
      relabel(list, kind);
      target?.focus();
      return;
    }
    const other = action === 'up' ? row.previousElementSibling : row.nextElementSibling;
    if (other?.hasAttribute('data-' + kind)) {
      if (action === 'up') other.before(row);
      else other.after(row);
    }
    relabel(list, kind);
    (btn.classList.contains('invisible')
      ? row.querySelector(`[data-${kind}-${action === 'up' ? 'down' : 'up'}]`) : btn)?.focus();
  }

  /** Adds a godfather then a godmother at the head of a baptism's witnesses,
   * their witness kind locked to godp and their sex set, the focus on the
   * godfather. */
  function godparents(btn) {
    ['F', 'M'].forEach(sex => {
      const row = add('witness', btn, sex === 'M');
      if (!row) return;
      row.querySelectorAll('select[name$="_kind"] option:not([value="godp"])')
        .forEach(option => option.remove());
      const select = row.querySelector(SEX_SELECT);
      if (select) {
        select.value = sex;
        sexPlaceholder(select);
      }
    });
  }

  /* ---- Events ---- */

  /** Gives the witness list of an event row the event chosen by its type
   * selector, showing the godparents button and the godp kind on the events
   * whose witnesses may be godparents. */
  function setEvt(select) {
    const row = select.closest('[data-event]');
    const list = row?.querySelector('[data-witnesses]');
    if (!list) return;
    const godp = GODP.includes(select.value);
    list.dataset.evt = select.value;
    const btn = row.querySelector('[data-witness-godp]');
    if (btn) btn.hidden = !godp;
    list.querySelectorAll('option[value="godp"]').forEach(option =>
      option.classList.toggle('d-none', !godp));
  }

  /** Custom name field of an event (selector_pevent, selector_fevent): shown
   * for a custom event, else set to the type chosen, emptied by "delete". */
  function showEventLabel(sel) {
    const wrapper = sel.closest('[data-event]')?.querySelector('.other_evts');
    const input = wrapper?.querySelector('input');
    if (!input) return;
    const id = sel.selectedOptions[0]?.id ?? '';
    const custom = id.startsWith('custom');
    input.value = id.startsWith('delete') ? ''
      : custom ? (input.defaultValue.startsWith('#') ? '' : input.defaultValue)
      : sel.value;
    wrapper.classList.toggle('d-none', !custom);
    if (custom && document.activeElement === sel) input.focus();
  }

  // Death and burial events of updind.txt (death_type, burial_type): their
  // type selector gives the event name, the event being sent only for a dead
  // person; a value typed in a field of the event while its type is unset, or
  // "of course dead", sets "died" or "buried".
  function evtName(sel) {
    const name = sel.closest('[data-event]')?.querySelector('input[name^="e_name"]');
    if (name) name.value = sel.name !== 'death' ? sel.value : UNSET_DEATH.includes(sel.value) ? '' : '#deat';
  }

  function evtTyped(field) {
    const sel = field.closest?.('[data-event]')?.querySelector('[data-evt-select]');
    if (!sel || sel === field || field.value === ''
        || (sel.name === 'death' ? !VAGUE_DEATH.includes(sel.value) : sel.value)) return;
    sel.value = sel.name === 'death' ? 'Death' : '#buri';
    evtName(sel);
  }

  /** Sorts the options of a select.sortable-select by group: an option
   * [data-insert="N"] starts the group N of the options [data-sort="N"]. */
  function sortSelectOptions(root = document) {
    root.querySelectorAll('select.sortable-select option[data-insert]').forEach(start => {
      const group = [...start.parentElement.querySelectorAll(
        `option[data-sort="${CSS.escape(start.dataset.insert)}"]`)];
      group.sort((a, b) => a.textContent.localeCompare(b.textContent, undefined, { sensitivity: 'base' }));
      start.after(...group);
    });
  }

  /* ---- Persons ---- */

  /** Link or create mode of a person (person_row): the fields of a person to
   * create show in create mode; in link mode, the label of a person known
   * to the base (person_link) links to its modification. */
  function personMode(sel) {
    const link = sel.value === 'link';
    const data = document.getElementById(sel.id + '_data');
    if (data) data.hidden = link;
    const label = document.getElementById(sel.id + '_mod');
    if (!label?.dataset.href) return;
    if (link) label.href = label.dataset.href;
    else label.removeAttribute('href');
  }

  /** After a link or create choice, focus on the first field of the person
   * left to fill: its sex (number field of sex_occ) while unknown, then its
   * first name, then its surname. */
  function personFocus(sel) {
    const pre = sel.id.slice(0, -'_p_selct'.length);
    const field = suffix => document.getElementById(pre + suffix);
    const sex = field('_sex');
    const empty = el => el && !el.value.trim();
    const target = sex?.tagName === 'SELECT' && sex.value === 'N' ? field('_occ')
      : empty(field('_fn')) ? field('_fn')
      : empty(field('_sn')) ? field('_sn')
      : null;
    target?.focus();
  }

  /** Placeholder of the number field of a sex_occ group: the sex letters
   * while the sex is unknown, then the default number. */
  function sexPlaceholder(select) {
    const input = select.parentElement.querySelector('[data-sex-occ]');
    if (input) input.placeholder = select.value === 'N'
      ? `${input.dataset.male}/${input.dataset.female}` : '0';
  }

  /** Sex of a letter typed in a sex_occ field: its localized letters, then
   * ? or n, m or h, f or w. */
  function sexOf(input, letter) {
    const l = letter.trim().toLowerCase();
    return l === input.dataset.male.toLowerCase() ? 'M'
      : l === input.dataset.female.toLowerCase() ? 'F'
      : { '?': 'N', n: 'N', m: 'M', h: 'M', f: 'F', w: 'F' }[l];
  }

  /** Shows or hides the surnames of the children, from the button of their
   * card header. */
  function showSurnames(btn, show) {
    btn.closest('.children')?.classList.toggle('sn-hidden', !show);
    btn.setAttribute('aria-pressed', show);
    const icon = btn.querySelector('i');
    icon?.classList.toggle('fa-eye', !show);
    icon?.classList.toggle('fa-eye-slash', show);
  }

  /* ---- Dates ---- */

  let months = null;

  /** Month fields of a date for the calendar of its selector <date>_cal: a
   * select of the month names (upd_data), the Gregorian ones for a calendar
   * without names of its own. */
  function changeCalendar(sel) {
    if (!months) {
      try {
        months = JSON.parse(document.getElementById('upd_months')?.textContent || '{}');
      } catch {
        months = {};
      }
    }
    const names = months[sel.value] || months.G;
    if (!names) return;
    const date = sel.id.slice(0, -'_cal'.length);
    for (const name of [date + '_mm', date + '_ormonth']) {
      const span = document.getElementById(name + '_sel');
      const field = span?.querySelector(`[name="${CSS.escape(name)}"]`);
      if (!field) continue;
      const v = field.value.toUpperCase();
      const mv = sel.value === 'F' && FRENCH_MONTHS[v] || v;
      const select = document.createElement('select');
      select.name = name;
      select.className = ['form-select', 'form-control-inline', 'd-inline-block', 'w-auto',
        'ps-sm-1', 'pe-lg-0', 'px-xl-2', ...[...field.classList].filter(c => c.startsWith('ms-'))].join(' ');
      names.forEach((m, i) => select.add(new Option(m, i || '', false, mv === '' ? !i : +mv === i)));
      span.replaceChildren(select);
    }
  }

  // A full day or month goes on to the next date field, but not a year, which
  // a precision or a second year may follow (1900/, 1900..1902); a Tab
  // right after such a move is ignored, so that dates typed with Tab land in
  // the right fields, and Backspace in an empty field goes back.
  let dateAutoFocus = null;

  function dateSibling(el, step) {
    if (!el.form || !DATE_FIELD.test(el.name)) return null;
    const group = el.name.replace(DATE_FIELD, '$1');
    const fields = [...el.form.elements].filter(f =>
      DATE_FIELD.test(f.name) && f.name.replace(DATE_FIELD, '$1') === group);
    const i = fields.indexOf(el) + step;
    return i < 0 ? null : fields[i] ?? null;
  }

  function dateNext(ev) {
    const el = ev.target;
    if (!ev.inputType?.startsWith('insert') || !DATE_FIELD.test(el.name)) return;
    if (el.maxLength !== 2 || el.value.length !== 2) return;
    const next = dateSibling(el, 1);
    if (!next) return;
    next.focus();
    next.select?.();
    dateAutoFocus = next;
  }

  /* ---- Sections ---- */

  function collapsed() {
    try {
      const keys = JSON.parse(localStorage.getItem(COLLAPSED));
      return Array.isArray(keys) ? keys : [];
    } catch {
      return [];
    }
  }

  /** Key of the section of a card_header toggle: form id and section id. */
  const sectionKey = btn => `${btn.closest('form')?.id}:${btn.closest('.card-header').id}`;

  const PERSON_PART = /^(.*?)_?(fn|first_name|sn|surname|occ)$/;
  const DATE_PART = /^(.+)_(dd|mm|yyyy)$/;
  const TITLE_PART = /^t_(ident|place|name|nth)(\d+)$/;
  const TITLE_DATE = /^t_date_(start|end)\d+$/;

  /** One-line summary of a section: the filled values of its fields, bold
   * when changed since the form opened. An event starts with its type, a
   * person reads "first name surname (number)", without the surname of its
   * placeholder (the father's), and a date reads day/month/year. A title
   * reads "title estate (name, nth) begin – end". */
  function summary(card) {
    const parts = [];
    const persons = {};
    const titles = {};
    let date = null;
    card.querySelectorAll(`input:not([type="hidden"], [type="radio"], [type="checkbox"]), textarea, ${EVENT_TYPE}`)
      .forEach(field => {
        if (field.closest('.d-none')) return;
        const opt = field.tagName === 'SELECT' && field.selectedOptions[0];
        const v = (opt ? (opt.value && opt.text) || '' : field.value).trim().replace(/\s+/g, ' ');
        const changed = opt ? !opt.defaultSelected : field.value !== field.defaultValue;
        const person = field.name?.match(PERSON_PART);
        const day = field.name?.match(DATE_PART);
        const title = field.name?.match(TITLE_PART);
        if (!day) date = null;
        if (v === '' || v === '0' || (person?.[2] === 'sn' && v === field.placeholder)) return;
        if (person) {
          const key = { first_name: 'fn', surname: 'sn' }[person[2]] ?? person[2];
          const p = persons[person[1]] ??= parts[parts.push({ fn: '', sn: '', occ: '' }) - 1];
          p[key] = v;
          p.changed ||= changed;
        } else if (title) {
          const t = titles[title[2]] ??= parts[parts.push({ ident: '', place: '', name: '', nth: '' }) - 1];
          t[title[1]] = v;
          t.changed ||= changed;
        } else if (day && date?.key === day[1]) {
          date.text += '/' + v;
          date.changed ||= changed;
        } else {
          const part = { text: v, changed };
          parts.push(part);
          if (day) {
            const bound = day[1].match(TITLE_DATE)?.[1];
            date = Object.assign(part, { key: day[1], sep: { start: ' ', end: ' – ' }[bound] });
          }
        }
      });
    const label = p => {
      if (p.text !== undefined) return p.text;
      const [head, details] = 'ident' in p ? [[p.ident, p.place], [p.name, p.nth]] : [[p.fn, p.sn], [p.occ]];
      const more = details.filter(Boolean).join(', ');
      return [...head, more && `(${more})`].filter(Boolean).join(' ');
    };
    return parts.flatMap((p, i) => {
      const text = label(p);
      const node = p.changed ? Object.assign(document.createElement('b'), { textContent: text }) : text;
      return i ? [p.sep ?? ' · ', node] : [node];
    });
  }

  /** Collapses or expands the section of a card_header toggle, saving the
   * state unless restoring it. */
  function setSection(btn, collapse, save = true) {
    const header = btn.closest('.card-header');
    const card = header.parentElement;
    [...card.children].forEach(el => { if (el !== header) el.hidden = collapse; });
    btn.setAttribute('aria-expanded', String(!collapse));
    btn.querySelector('i')?.classList.toggle('fa-rotate-270', collapse);
    header.querySelector('[data-section-summary]')?.replaceChildren(...(collapse ? summary(card) : []));
    if (!save) return;
    const key = sectionKey(btn);
    const keys = collapsed().filter(k => k !== key);
    if (collapse) keys.push(key);
    try {
      localStorage.setItem(COLLAPSED, JSON.stringify(keys));
    } catch { /* storage unavailable */ }
  }

  /** Expands the section of a link target (navigation bar). */
  function expandTarget() {
    const id = decodeURIComponent(location.hash.slice(1));
    reveal(id ? document.getElementById(id) : null);
  }

  /** Focus on the sex of a new child, asked by the link #add-child: the
   * empty row of a family without children, else a row added at the end. */
  function newChild() {
    const row = [...document.querySelectorAll('[data-child]')].pop();
    if (row?.querySelector('input[name$="_fn"]')?.value !== '') return altKey('KeyA');
    reveal(row);
    row.querySelector('input[type="text"]')?.focus();
  }

  /* ---- Keys ---- */

  /** Event row of the marriage of the family form or of the birth of the
   * person form, else the first one. */
  function mainEvent() {
    const names = [...document.querySelectorAll('[data-event] [name^="e_name"]')];
    return (names.find(el => el.value === '#marr' || el.value === '#birt') || names[0])
      ?.closest('[data-event]');
  }

  /** Runs a key of ROW_KEYS from a number field of a witness, a child or a
   * related person: focus on the same number field of the next or previous
   * row of its list, or the row moved down or up, the focus kept. */
  function rowKey(input, key) {
    const row = input.closest(ROWS);
    const kind = ['child', 'relation', 'witness'].find(k => row.hasAttribute('data-' + k));
    if (key === 'up' || key === 'down') {
      const btn = row.querySelector(`[data-${kind}-${key}]`);
      if (btn) act(kind, key, btn);
      input.focus();
      return;
    }
    const other = key === 'next' ? row.nextElementSibling : row.previousElementSibling;
    if (!other?.hasAttribute('data-' + kind)) return;
    const k = [...row.querySelectorAll(ROW_FIELDS)].indexOf(input);
    const fields = other.querySelectorAll(ROW_FIELDS);
    (fields[k] || fields[0])?.focus();
  }

  /** Runs a key of ALT_KEYS: a button clicked or a field focused, its
   * section expanded. */
  function altKey(code) {
    const el = ALT_KEYS[code]?.();
    if (!el) return false;
    reveal(el);
    if (el.tagName === 'BUTTON') el.click();
    else el.focus();
    return true;
  }

  /* ---- Form ---- */

  /** Focus at load: the insertion point asked by the server (data-insert),
   * else in the family form the first empty field among the first names of
   * the spouses, the place of the marriage and the first names of the
   * children. */
  function initFormFocus(form) {
    const id = form.dataset.insert?.split('/')[0];
    const target = id ? document.getElementById(id)
      : form.id === 'updfam' && [
        ...form.querySelectorAll('#pa1_fn, #pa2_fn'),
        ALT_KEYS.KeyS(),
        ...form.querySelectorAll('[data-child] input[name$="_fn"]')
      ].find(el => el?.offsetParent && el.value === '');
    if (target) target.focus();
  }

  /** On a redisplay of the form (data-redisplay), scrolls back to the
   * insertion or swap point submitted. */
  function initInsertScroll(form) {
    try {
      const name = sessionStorage.getItem(INSERT_POINT);
      sessionStorage.removeItem(INSERT_POINT);
      if ('redisplay' in form.dataset && name) {
        const el = form.elements.namedItem(name);
        (el instanceof Element ? el : el?.[0])?.scrollIntoView({ block: 'center' });
      }
    } catch { /* storage unavailable */ }
    form.addEventListener('submit', ev => {
      const el = [...form.elements].find(el => /^(e\d+_)?(ins|inv|add)_/.test(el.name)
        && (el.checked || el === ev.submitter || (el.tagName === 'SELECT' && +el.value > 0)));
      try {
        if (el) sessionStorage.setItem(INSERT_POINT, el.name);
        else sessionStorage.removeItem(INSERT_POINT);
      } catch { /* storage unavailable */ }
    });
  }

  /** Stops the sending of a person, own (even unchanged, so that a person so
   * named is renamed when edited) or created, one of whose names has no
   * letter nor digit, the unknown person "? ?" excepted
   * (Update.one_name_unknown, refused by the server): message in
   * data-blank-name. A linked person and the redisplays (named submitter)
   * are left to the server. */
  function initNameCheck(form) {
    const msg = form.dataset.blankName;
    if (!msg) return;
    form.addEventListener('submit', ev => {
      if (ev.submitter?.name) return;
      for (const fn of form.querySelectorAll('input[name="first_name"], input[name$="_fn"]')) {
        const pre = fn.name === 'first_name' ? null : fn.name.slice(0, -2);
        const sn = form.elements.namedItem(pre === null ? 'surname' : pre + 'sn');
        if (!(sn instanceof HTMLInputElement)
          || (pre !== null && form.elements.namedItem(pre + 'p')?.value === 'link')) continue;
        const f = fn.value.trim();
        const s = sn.value.trim();
        if (!f || !s || (f === '?' && s === '?')) continue;
        const bad = BLANK_NAME.test(f) ? fn : BLANK_NAME.test(s) ? sn : null;
        if (!bad) continue;
        ev.preventDefault();
        ev.stopImmediatePropagation();
        reveal(bad);
        bad.setCustomValidity(msg);
        bad.reportValidity();
        return;
      }
    }, true);
    form.addEventListener('input', ev => {
      if (ev.target.matches?.(NAME_FIELDS)) ev.target.setCustomValidity('');
    });
  }

  /** On the person form, while the person is the unknown "? ?" and a text
   * field is filled (Update.person_has_data, refused by the server), shows
   * the alert .unknown-data, marks the names and the filled fields, and
   * stops the sending: the person is to be named, or the fields emptied. */
  function initUnknownCheck(form) {
    const alert = form.querySelector('.unknown-data');
    const fn = form.elements.namedItem('first_name');
    const sn = form.elements.namedItem('surname');
    if (!alert || !(fn instanceof HTMLInputElement)
      || !(sn instanceof HTMLInputElement)) return;
    let marked = [];
    const check = () => {
      const filled = fn.value.trim() === '?' && sn.value.trim() === '?'
        ? [...form.querySelectorAll('input[type="text"], input:not([type]), textarea')]
          .filter(el => el !== fn && el !== sn && el.name && !el.disabled
            && !NOT_DATA.test(el.name) && el.value.trim() !== '')
        : [];
      marked.forEach(el => el.classList.remove('is-invalid'));
      marked = filled.length ? [fn, sn, ...filled] : [];
      marked.forEach(el => el.classList.add('is-invalid'));
      alert.hidden = !filled.length;
      return filled;
    };
    check().forEach(reveal);
    form.addEventListener('input', check);
    form.addEventListener('submit', ev => {
      if (ev.submitter?.name) return;
      const filled = check();
      if (!filled.length) return;
      ev.preventDefault();
      ev.stopImmediatePropagation();
      filled.forEach(reveal);
      alert.scrollIntoView({ block: 'center' });
    }, true);
  }

  /** Kind → map from "<list key>:<number>" to the number in page order. */
  function orders(form) {
    const maps = {};
    for (const [kind, k] of Object.entries(KINDS)) {
      const map = maps[kind] = new Map();
      const base = k.base ?? 1;
      if (k.all) {
        form.querySelectorAll(`[data-${kind}]`).forEach((row, i) =>
          map.set(':' + row.getAttribute('data-' + kind), i + base));
      } else {
        form.querySelectorAll(`[data-${k.list}]`).forEach(list => {
          const key = k.listKey ? k.listKey(list) : '';
          rows(list, kind).forEach((row, i) =>
            map.set(key + ':' + row.getAttribute('data-' + kind), i + base));
        });
      }
    }
    return maps;
  }

  /** Name of field name once the rows are renumbered. */
  function renumber(name, maps) {
    let m = WITNESS_FIELD.exec(name);
    if (m) {
      const e = maps.event.get(':' + m[1]) ?? m[1];
      const w = maps.witness.get(m[1] + ':' + m[2]) ?? m[2];
      return `e${e}_witn${w}${name.slice(m[0].length)}`;
    }
    for (const [kind, k] of Object.entries(KINDS)) {
      m = k.field?.exec(name);
      if (m) {
        const n = maps[kind].get((k.key ? k.key(m) : '') + ':' + m[2]);
        return n === undefined ? name : m[1] + n + name.slice(m[0].length);
      }
    }
    return name;
  }

  /* ---- Listeners ---- */

  document.addEventListener('click', ev => {
    const t = ev.target;
    const section = t.closest('[data-section]');
    if (section) return setSection(section, section.getAttribute('aria-expanded') === 'true');
    // the button of the navigation bar collapses all the sections, else expands them
    if (t.closest('[data-sections]')) {
      const all = [...document.querySelectorAll('[data-section]')];
      const collapse = all.some(btn => btn.getAttribute('aria-expanded') === 'true');
      return all.forEach(btn => setSection(btn, collapse));
    }
    // the union note moves to the marriage note (transfer button of updfam)
    const transfer = t.closest('.transfer-btn');
    if (transfer) {
      const notes = document.getElementById('notes_comments');
      const target = document.querySelector('[data-marr]');
      if (!notes || !target) return;
      target.value = notes.value;
      notes.value = '';
      window.autosize?.update(target);
      transfer.classList.add('d-none');
      return;
    }
    const sn = t.closest('[data-sn-toggle]');
    if (sn) return showSurnames(sn, sn.getAttribute('aria-pressed') !== 'true');
    const godp = t.closest('[data-witness-godp]');
    if (godp) return godparents(godp);
    const btn = t.closest(ACTION_BUTTON);
    if (!btn) return;
    for (const kind in KINDS) {
      const action = ACTIONS.find(a => btn.hasAttribute(`data-${kind}-${a}`));
      if (action) return act(kind, action, btn);
    }
  });

  document.addEventListener('change', ev => {
    const el = ev.target;
    if (el.matches(PEVENT_TYPE)) setEvt(el);
    if (el.matches(EVENT_TYPE)) showEventLabel(el);
    if (el.matches('[data-evt-select]')) evtName(el);
    if (el.matches(PERSON_MODE)) {
      personMode(el);
      personFocus(el);
    }
    if (el.matches(SEX_SELECT)) sexPlaceholder(el);
    if (el.matches('select[id$="_cal"]')) changeCalendar(el);
  });

  document.addEventListener('input', ev => {
    evtTyped(ev.target);
    dateNext(ev);
  });

  // A sex letter sets the sex selector and goes on to the next field; the
  // number field keeps only digits.
  document.addEventListener('beforeinput', ev => {
    const input = ev.target;
    if (!input.matches?.('[data-sex-occ]') || !ev.data || /^\d+$/.test(ev.data)) return;
    ev.preventDefault();
    const sex = sexOf(input, ev.data);
    const select = input.parentElement.querySelector('select');
    if (!sex || !select) return;
    select.value = sex;
    sexPlaceholder(select);
    document.getElementById(input.dataset.sexOcc)?.focus();
  });

  document.addEventListener('keydown', ev => {
    const el = ev.target;
    const auto = el === dateAutoFocus;
    dateAutoFocus = null;
    const mods = ev.ctrlKey || ev.metaKey;
    if (ev.key === 'Tab' && auto && !ev.shiftKey) {
      ev.preventDefault();
    } else if (ev.altKey && !mods && ALT_KEYS[ev.code]) {
      if (altKey(ev.code)) ev.preventDefault();
    } else if (ROW_KEYS[ev.code] && !ev.altKey && !mods
        && el.matches?.(ROW_FIELDS) && el.closest(ROWS)) {
      ev.preventDefault();
      rowKey(el, ROW_KEYS[ev.code]);
    } else if (ev.key === 'Backspace' && el.tagName === 'INPUT' && el.value === '') {
      const prev = dateSibling(el, -1);
      if (!prev) return;
      ev.preventDefault();
      prev.focus();
      prev.setSelectionRange?.(prev.value.length, prev.value.length);
    } else if (ev.key === 'Enter' && !ev.shiftKey && !ev.isComposing
        && !ev.defaultPrevented && el.matches?.('[data-enter-submit]')) {
      // defaultPrevented: Enter chose a suggestion of the autocompletion
      ev.preventDefault();
      el.form?.requestSubmit();
    }
  });

  // formdata does not bubble: listen in the capture phase
  document.addEventListener('formdata', ev => {
    if (!ev.target.matches(FORM)) return;
    const maps = orders(ev.target);
    if (Object.values(maps).every(map => !map.size)) return;
    const fd = ev.formData;
    const entries = [...fd.entries()];
    entries.forEach(([name]) => fd.delete(name));
    entries.forEach(([name, v]) => fd.append(renumber(name, maps), v));
  }, true);

  // The navigation bar marks the page scrolled under it.
  const bannerState = () =>
    document.getElementById('banner')?.classList.toggle('scrolled', window.scrollY > 35);
  document.addEventListener('scroll', bannerState, { passive: true });
  window.addEventListener('hashchange', expandTarget);

  /** Help popover of the forms (help_button), opening towards the page from
   * its header, at the left of its button, else under it. */
  function initHelp() {
    const btn = document.getElementById('upd-help');
    const tpl = btn?.nextElementSibling;
    if (!tpl || !window.bootstrap) return;
    new bootstrap.Popover(btn, {
      html: true,
      trigger: 'focus',
      placement: 'left',
      fallbackPlacements: ['bottom-end'],
      popperConfig: config => ({ ...config, placement: 'left-start' }),
      customClass: 'upd-help-popover',
      content: tpl.innerHTML,
      allowList: { ...bootstrap.Tooltip.Default.allowList, kbd: [] }
    });
  }

  function init() {
    const form = document.querySelector(FORM);
    if (!form) return;
    window.addClearButtonToInputs?.();
    initHelp();
    // the access keys of the menu bar, clashing with ALT_KEYS, are dropped
    // with their mention in the titles
    document.querySelectorAll('[accesskey]').forEach(el => {
      const key = ` (${el.accessKey})`;
      if (el.title.endsWith(key)) el.title = el.title.slice(0, -key.length);
      el.removeAttribute('accesskey');
    });
    sortSelectOptions();
    document.querySelectorAll('.other_evts').forEach(evt => {
      const input = evt.querySelector('input');
      evt.classList.toggle('d-none', !(input?.value && !input.value.startsWith('#')));
    });
    document.querySelectorAll(PERSON_MODE).forEach(personMode);
    document.querySelectorAll(SEX_SELECT).forEach(sexPlaceholder);
    document.querySelectorAll('select[id$="_cal"]').forEach(sel => {
      if (sel.value === 'F' || sel.value === 'H') changeCalendar(sel);
    });
    Object.entries(KINDS).forEach(([kind, k]) =>
      document.querySelectorAll(`[data-${k.list}]`).forEach(list => relabel(list, kind)));
    document.querySelectorAll(PEVENT_TYPE).forEach(setEvt);
    // the surnames of the children show when one differs from the father's
    document.querySelectorAll('[data-sn-toggle]').forEach(btn => showSurnames(btn,
      [...(btn.closest('.children')?.querySelectorAll('.person-sn input') ?? [])]
        .some(input => input.value && input.value !== input.placeholder)));
    // an empty event invites to type one, the header button adding the next
    document.querySelectorAll('.card-header [data-event-add]').forEach(btn => {
      const list = listOf(KINDS.event, btn);
      if (list && !rows(list, 'event').length) add('event', btn, false);
    });
    const keys = collapsed();
    document.querySelectorAll('[data-section]').forEach(btn => {
      if (keys.includes(sectionKey(btn))) setSection(btn, true, false);
    });
    expandTarget();
    if (location.hash === '#add-child') newChild();
    else initFormFocus(form);
    initInsertScroll(form);
    initNameCheck(form);
    initUnknownCheck(form);
    bannerState();
    if (window.bootstrap) bootstrap.ScrollSpy.getOrCreateInstance(document.body, { target: '#banner' });
  }

  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
