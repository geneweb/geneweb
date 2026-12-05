/**
 * upd_form.js — rows added, moved and removed in place in the update forms
 * (updind.txt, updfam.txt), without a round trip to the server.
 *
 * A row kind (witness, event, title...) has lists [data-<list>] of rows
 * [data-<kind>] (their number) and the buttons [data-<kind>-add],
 * [data-<kind>-up] and [data-<kind>-del] of the row_add and row_tools macros
 * (upd_utils.txt).
 * A new row is cloned from <template id="tpl_<kind>">, its fields renamed
 * after its number. On submit, the rows are renumbered in page order, from
 * the base the server reads them from up to the first missing number.
 */
;(function () {
  'use strict';

  // Events whose witnesses may be godparents.
  const GODP = ['#bapt', '#ondo', '#cbap'];

  // Number of the rows in the templates, but those of witnesses.
  const TOKEN = /(?<!\d)99999(?!\d)/g;
  const byToken = (v, list, n) => v.replace(TOKEN, n);

  const KINDS = {
    // Witnesses of event <list number>: fields e0_witn0* in the template.
    witness: {
      list: 'witnesses',
      listKey: list => list.dataset.witnesses,
      rename: (v, list, n) =>
        v.replace(/e0_witn0(?!\d)/g, `e${list.dataset.witnesses}_witn${n}`),
      added(list, row) {
        const e = list.dataset.witnesses;
        const evt = list.dataset.evt;
        if (GODP.includes(evt)) {
          row.querySelector('option[value="godp"]').classList.remove('d-none');
        } else if (evt === '#deat' && !document.getElementById('e_name' + e)?.value) {
          window.set_death_focus?.(e);
        } else if (evt === '#buri' || evt === '#crem') {
          window.set_buri?.(e);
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
        window.sortSelectOptions?.(row);
        row.querySelector('option[data-insert]').selected = true;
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
    // Strings of the lists qualifier, alias..., numbered from 0; the last
    // row of a list is emptied, not removed.
    item: {
      list: 'items',
      field: /^(qualifier|alias|first_name_alias|surname_alias)(\d+)$/,
      key: m => m[1],
      listKey: list => list.dataset.items,
      base: 0,
      keep: true,
      tpl: list => list.dataset.items
    },
    child: {
      list: 'children',
      field: /^(ch)(\d+)(?!\d)/
    }
  };
  const ACTIONS = ['add', 'up', 'del'];
  const WITNESS_FIELD = /^e(\d+)_witn(\d+)(?!\d)/;

  const rows = (list, kind) => list.querySelectorAll(`:scope > [data-${kind}]`);
  const next = (els, kind) =>
    1 + Math.max(0, ...Array.from(els, el => +el.getAttribute('data-' + kind)));
  const listOf = (k, btn) => btn.closest(`[data-${k.list}]`);

  function relabel(list, kind) {
    rows(list, kind).forEach((row, i) => {
      const num = row.querySelector(`[data-${kind}-num]`);
      if (num) num.textContent = i + 1;
      row.querySelector(`[data-${kind}-up]`).hidden = i === 0;
    });
  }

  /** Field behaviours bound at page load, for a row added later. */
  function bind(row) {
    window.initSelectToggle?.(row);
    window.PersonPicker?.bindGroups(row);
    row.querySelectorAll('input[list]').forEach(input =>
      window.GenewebAutocomplete?.enhance(input));
    window.autosize?.(row.querySelectorAll('textarea'));
  }

  function add(kind, btn) {
    const k = KINDS[kind];
    const list = listOf(k, btn);
    const n = k.number ? k.number(list) : next(rows(list, kind), kind);
    const rename = k.rename || byToken;
    const row = document.getElementById('tpl_' + (k.tpl ? k.tpl(list) : kind))
      .content.firstElementChild.cloneNode(true);
    [row, ...row.querySelectorAll('*')].forEach(el => {
      for (const a of el.attributes) {
        const v = rename(a.value, list, n);
        if (v !== a.value) a.value = v;
      }
    });
    row.setAttribute('data-' + kind, n);
    (btn.closest(`[data-${kind}]`) || btn.parentElement).after(row);
    relabel(list, kind);
    k.added?.(list, row);
    bind(row);
    (k.focus ? k.focus(row) : row.querySelector('input[type="text"]'))?.focus();
    return row;
  }

  /** Adds a godmother and a godfather at the head of a baptism's witnesses,
   * their witness kind locked to godp and their role under their number. */
  function godparents(btn) {
    ['F', 'M'].forEach(sex => {
      const row = add('witness', btn);
      row.querySelectorAll('select[name$="_kind"] option:not([value="godp"])')
        .forEach(option => option.remove());
      row.querySelector(`input[type="radio"][value="${sex}"]`).checked = true;
      row.querySelector('[data-witness-role]').textContent =
        btn.dataset[sex === 'F' ? 'godmother' : 'godfather'];
    });
  }

  /** Gives the witness list of an event row the event chosen by its type
   * selector, showing the godparents button and the godp kind on the events
   * whose witnesses may be godparents. */
  function setEvt(select) {
    const list = select.closest('[data-event]')?.querySelector('[data-witnesses]');
    if (!list) return;
    const godp = GODP.includes(select.value);
    list.dataset.evt = select.value;
    list.querySelector('[data-witness-godp]').hidden = !godp;
    list.querySelectorAll('option[value="godp"]').forEach(option =>
      option.classList.toggle('d-none', !godp));
  }

  function act(kind, action, btn) {
    if (action === 'add') return add(kind, btn);
    const list = listOf(KINDS[kind], btn);
    const row = btn.closest(`[data-${kind}]`);
    if (action === 'up') {
      const prev = row.previousElementSibling;
      if (prev?.hasAttribute('data-' + kind)) prev.before(row);
      relabel(list, kind);
      btn.focus();
    } else if (KINDS[kind].keep && rows(list, kind).length === 1) {
      row.querySelectorAll('input').forEach(input => { input.value = ''; });
      row.querySelector('input')?.focus();
    } else {
      const target = row.nextElementSibling?.querySelector(`[data-${kind}-del]`)
        || list.querySelector(`[data-${kind}-add]`);
      row.remove();
      relabel(list, kind);
      target?.focus();
    }
  }

  document.addEventListener('click', ev => {
    const godp = ev.target.closest('[data-witness-godp]');
    if (godp) return godparents(godp);
    for (const kind in KINDS) {
      for (const action of ACTIONS) {
        const btn = ev.target.closest(`[data-${kind}-${action}]`);
        if (btn) return act(kind, action, btn);
      }
    }
  });

  // Type selector of a personal event of updind.txt (selector_pevent).
  const PEVENT_TYPE = 'select[id^="pevent_select"]';
  document.addEventListener('change', ev => {
    if (ev.target.matches(PEVENT_TYPE)) setEvt(ev.target);
  });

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

  // formdata does not bubble: listen in the capture phase
  document.addEventListener('formdata', ev => {
    const maps = orders(ev.target);
    if (Object.values(maps).every(map => !map.size)) return;
    const fd = ev.formData;
    const entries = Array.from(fd.entries());
    entries.forEach(([name]) => fd.delete(name));
    entries.forEach(([name, v]) => fd.append(renumber(name, maps), v));
  }, true);

  function init() {
    Object.entries(KINDS).forEach(([kind, k]) =>
      document.querySelectorAll(`[data-${k.list}]`).forEach(list => relabel(list, kind)));
    document.querySelectorAll(PEVENT_TYPE).forEach(setEvt);
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
