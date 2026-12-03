// Bulk corrections of places (m=PLACE_TERMS&fix=...), table.plan-keys:
// the lines come unchecked; Up and Down (or Return) move from the field of a
// new place to the one of the previous or next line, without submitting the
// form; a line whose new place is edited gets checked. The submit button asks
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
