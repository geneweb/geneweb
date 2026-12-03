/**
 * upd_form.js — rows added, moved and removed in place in the update forms
 * (updind.txt, updfam.txt), without a round trip to the server.
 *
 * A row kind (witness, event) has lists [data-<list>] of rows [data-<kind>]
 * (their number) and the buttons [data-<kind>-add], [data-<kind>-up] and
 * [data-<kind>-del] of the row_add and row_tools macros (upd_utils.txt). A
 * new row is cloned from <template id="tpl_<kind>">, its fields renamed
 * after its number. On submit, the rows are renumbered 1…n in page order,
 * as the server reads them up to the first missing number.
 */
;(function () {
  'use strict';

  const KINDS = {
    // Witnesses of event <list number>: fields e0_witn0* in the template.
    witness: {
      list: 'witnesses',
      number: list => next(rows(list, 'witness'), 'witness'),
      rename: (v, list, n) =>
        v.replace(/e0_witn0(?!\d)/g, `e${list.dataset.witnesses}_witn${n}`),
      focus: row => row.querySelector('input[type="text"]'),
      added(list, row) {
        const e = list.dataset.witnesses;
        const evt = list.dataset.evt;
        if (evt === '#bapt') {
          const godp = row.querySelector('option[value="godp"]');
          godp.classList.remove('d-none');
          godp.selected = true;
        } else if (evt === '#deat' && !document.getElementById('e_name' + e)?.value) {
          window.set_death_focus?.(e);
        } else if (evt === '#buri' || evt === '#crem') {
          window.set_buri?.(e);
        }
      }
    },
    // Events: fields e_name99999, e_date99999*… in the template; numbered in
    // the whole form, the fixed events of updind (birth…) included.
    event: {
      list: 'events',
      number: list => next(list.closest('form').querySelectorAll('[data-event]'), 'event'),
      rename: (v, list, n) => v.replace(/(?<!\d)99999(?!\d)/g, n),
      focus: row => row.querySelector('select'),
      added(list, row) {
        window.sortSelectOptions?.(row);
        row.querySelector('option[data-insert]').selected = true;
      }
    }
  };
  const ACTIONS = ['add', 'up', 'del'];
  const WITNESS_FIELD = /^e(\d+)_witn(\d+)(?!\d)/;
  const EVENT_FIELD = /^(e_name|e_date|e_place|e_note|e_src)(\d+)(?!\d)/;

  const rows = (list, kind) => list.querySelectorAll(`:scope > [data-${kind}]`);
  const next = (els, kind) =>
    1 + Math.max(0, ...Array.from(els, el => +el.getAttribute('data-' + kind)));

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
    const list = btn.closest(`[data-${k.list}]`);
    const n = k.number(list);
    const row = document.getElementById('tpl_' + kind)
      .content.firstElementChild.cloneNode(true);
    [row, ...row.querySelectorAll('*')].forEach(el => {
      for (const a of el.attributes) {
        const v = k.rename(a.value, list, n);
        if (v !== a.value) a.value = v;
      }
    });
    row.setAttribute('data-' + kind, n);
    (btn.closest(`[data-${kind}]`) || btn.parentElement).after(row);
    relabel(list, kind);
    k.added?.(list, row);
    bind(row);
    k.focus(row)?.focus();
  }

  function act(kind, action, btn) {
    if (action === 'add') return add(kind, btn);
    const list = btn.closest(`[data-${KINDS[kind].list}]`);
    const row = btn.closest(`[data-${kind}]`);
    if (action === 'up') {
      const prev = row.previousElementSibling;
      if (prev?.hasAttribute('data-' + kind)) prev.before(row);
      relabel(list, kind);
      btn.focus();
    } else {
      const target = row.nextElementSibling?.querySelector(`[data-${kind}-del]`)
        || list.querySelector(`[data-${kind}-add]`);
      row.remove();
      relabel(list, kind);
      target.focus();
    }
  }

  document.addEventListener('click', ev => {
    for (const kind in KINDS) {
      for (const action of ACTIONS) {
        const btn = ev.target.closest(`[data-${kind}-${action}]`);
        if (btn) return act(kind, action, btn);
      }
    }
  });

  /** Name of field k once events and witnesses are renumbered. */
  function renumber(k, events, witnesses) {
    let m = WITNESS_FIELD.exec(k);
    if (m) {
      const e = events.get(m[1]) ?? m[1];
      const w = witnesses.get(m[1] + ':' + m[2]) ?? m[2];
      return `e${e}_witn${w}${k.slice(m[0].length)}`;
    }
    m = EVENT_FIELD.exec(k);
    return m ? m[1] + (events.get(m[2]) ?? m[2]) + k.slice(m[0].length) : k;
  }

  // formdata does not bubble: listen in the capture phase
  document.addEventListener('formdata', ev => {
    const form = ev.target;
    const events = new Map();
    const witnesses = new Map();
    form.querySelectorAll('[data-event]').forEach((el, i) =>
      events.set(el.dataset.event, i + 1));
    form.querySelectorAll('[data-witnesses]').forEach(list =>
      rows(list, 'witness').forEach((row, i) =>
        witnesses.set(list.dataset.witnesses + ':' + row.dataset.witness, i + 1)));
    if (!events.size && !witnesses.size) return;
    const fd = ev.formData;
    const entries = Array.from(fd.entries());
    entries.forEach(([k]) => fd.delete(k));
    entries.forEach(([k, v]) => fd.append(renumber(k, events, witnesses), v));
  }, true);

  const init = () => Object.entries(KINDS).forEach(([kind, k]) =>
    document.querySelectorAll(`[data-${k.list}]`).forEach(list => relabel(list, kind)));
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
