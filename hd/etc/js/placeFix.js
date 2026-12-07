/* global PlaceRef */
// Bulk corrections of places (m=PLACE_TERMS&fix=...), table.plan-keys:
// the lines come unchecked; Up and Down (or Return) move from the field of a
// new place to the one of the previous or next line, without submitting the
// form; Shift+Space checks or unchecks the line; a line whose new place is
// edited gets checked. The submit button asks
// for a confirmation of the lines checked. After a refused confirmation, the
// first refused line has the focus.
(function () {
  'use strict';
  const table = document.querySelector('table.plan-keys');
  if (!table) return;
  const form = table.closest('form');
  const rows = Array.from(table.querySelectorAll('tbody tr'));
  const field = (row) => row.querySelector('input[type="text"]');
  const box = (row) => row.querySelector('input[type="checkbox"]');
  const fields = rows.map(field).filter((f) => f);

  const move = (f, step) => {
    const g = fields[fields.indexOf(f) + step];
    if (g) {
      g.focus();
      g.setSelectionRange(g.value.length, g.value.length);
    }
  };

  rows.forEach((row) => {
    const f = field(row);
    if (!f) return;
    f.addEventListener('keydown', (e) => {
      if (e.isComposing) return;
      if (e.key === 'ArrowDown' || e.key === 'Enter') {
        e.preventDefault();
        move(f, 1);
      } else if (e.key === 'ArrowUp') {
        e.preventDefault();
        move(f, -1);
      } else if (e.key === ' ' && e.shiftKey) {
        // Shift+Space: the line checked or unchecked, no space typed
        e.preventDefault();
        const b = box(row);
        if (b) b.checked = !b.checked;
      }
    });
    f.addEventListener('input', () => {
      const b = box(row);
      if (b) b.checked = f.value !== f.defaultValue || b.checked;
    });
  });

  form.addEventListener('submit', (e) => {
    const n = rows.filter((r) => box(r) && box(r).checked).length;
    if (n === 0) {
      e.preventDefault();
      window.alert(table.dataset.none);
    } else if (!window.confirm(table.dataset.confirm.replace('%d', n))) {
      e.preventDefault();
    }
  });

  const first = table.querySelector('input.is-invalid') || fields[0];
  if (first) first.focus();
})();

// The previews of the place corrections (table.place-plan): the button with
// a globe of a line compares its new place with the reference sources, as in
// the editor of the books (placeRef.js); a choice is inserted in the field of
// the line, which gets checked. Again on the same text, the button closes the
// panel.
(function () {
  'use strict';
  const table = document.querySelector('table.place-plan');
  if (!table || typeof PlaceRef === 'undefined') return;
  const labels = table.dataset;
  const cols = table.querySelector('tbody tr')?.children.length ?? 1;
  const el = (tag, cls = '', ...kids) => {
    const e = document.createElement(tag);
    e.className = cls;
    e.append(...kids);
    return e;
  };
  table.querySelectorAll('button.place-ref').forEach((b) => {
    b.title = labels.ref;
    b.setAttribute('aria-label', labels.ref);
  });

  const panelOf = (row) => {
    const next = row.nextElementSibling;
    return next?.classList.contains('place-ref-row') ? next : null;
  };
  const close = (row) => {
    panelOf(row)?.remove();
    row.querySelector('button.place-ref')?.setAttribute('aria-expanded', 'false');
  };

  const lookup = (row) => {
    const field = row.querySelector('input[type="text"]');
    const button = row.querySelector('button.place-ref');
    const value = field?.value.trim();
    if (!value) return;
    const open = panelOf(row);
    if (open && open.dataset.searched === value) {
      close(row);
      return;
    }
    close(row);
    const td = el('td');
    td.colSpan = cols;
    const card = el('div', 'book-ref card shadow-sm small px-3 py-2');
    card.setAttribute('aria-live', 'polite');
    td.append(card);
    const panel = el('tr', 'place-ref-row', td);
    panel.dataset.searched = value;
    row.after(panel);
    card.addEventListener('click', (ev) => {
      const v = ev.target.closest('[data-v]')?.dataset.v;
      if (!v) return;
      field.setRangeText(v, field.selectionStart, field.selectionEnd, 'end');
      field.dispatchEvent(new Event('input'));
      field.focus();
    });
    const { terms, parts } = PlaceRef.sources(value, {
      data: 'place',
      inverted: 'inverted' in labels,
      lang: document.documentElement.lang || 'en',
      labels
    });
    const icon = button.firstElementChild;
    icon.className = 'spinner-border spinner-border-sm';
    button.setAttribute('aria-expanded', 'true');
    const show = (groups, pending) => {
      if (!panel.isConnected) return;
      const nodes = PlaceRef.nodes(groups, terms, labels);
      if (!nodes.length && pending) return;
      card.replaceChildren(el('div', 'book-ref-cols', ...(nodes.length ? nodes : [labels.none])));
    };
    PlaceRef.collect(parts, show)
      .catch((err) => {
        console.error('reference sources', err);
        if (panel.isConnected) card.replaceChildren(el('div', 'text-danger', labels.error));
      })
      .finally(() => { icon.className = 'fa fa-globe'; });
  };

  table.addEventListener('click', (ev) => {
    const b = ev.target.closest('button.place-ref');
    if (b) lookup(b.closest('tr'));
  });
})();
