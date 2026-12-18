/* m=L (list.txt): renders the persons of list-data, prepared and sorted by
   name in UpdateDataDisplay, sorted by name or by date, with their dates and
   parents shown or hidden without reloading; the choices stay in the URL. */
(function () {
  'use strict';

  const box = document.getElementById('list-persons');
  const data = document.getElementById('list-data');
  if (!box || !data) return;
  // [access, first name, surname, occ, sex, dates, parents, year, marks, iper]
  const rows = JSON.parse(data.textContent);
  const prefix = box.dataset.prefix;
  const wizard = 'wizard' in box.dataset;
  const order = document.getElementById('list-order');
  const ESC = { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' };
  const esc = s => s.replace(/[&<>"]/g, c => ESC[c]);
  let byDate = null;

  const row = r => '<div class="ms-4">'
    + (r[8] ? '<span class="font-monospace me-2">' + r[8] + '</span>' : '')
    + '<a href="' + prefix + r[0] + '">' + esc(r[1]) + ' ' + esc(r[2]) + '</a>'
    + (r[5] ? '<span class="list-dates"> <bdo dir="ltr">' + (wizard
      ? '<a href="' + prefix + 'm=MOD_IND&i=' + r[9] + '">' + r[5] + '</a>'
      : r[5]) + '</bdo></span>' : '')
    + (r[6] ? '<span class="list-parents">, ' + r[6] + '</span>' : '')
    + '</div>';

  // By year, those without year last, then in the order by name.
  const dated = () => byDate ??= rows.map((r, i) => [r, i])
    .sort((a, b) => (a[0][7] ?? Infinity) - (b[0][7] ?? Infinity) || a[1] - b[1])
    .map(x => x[0]);

  const render = () => {
    const date = box.dataset.datesort === '1';
    box.innerHTML = (date ? dated() : rows).map(row).join('');
    if (order) order.textContent = date ? order.dataset.date : order.dataset.name;
    const to = document.querySelector('[data-list="datesort"] span');
    if (to) to.textContent = date ? to.dataset.on : to.dataset.off;
  };

  const keep = (key, value) => {
    const url = new URL(location.href);
    if (value === null) url.searchParams.delete(key);
    else url.searchParams.set(key, value);
    history.replaceState(history.state, '', url);
  };

  document.querySelectorAll('[data-list]').forEach(btn => {
    btn.addEventListener('click', () => {
      const key = btn.dataset.list;
      const on = btn.getAttribute('aria-pressed') !== 'true';
      btn.setAttribute('aria-pressed', String(on));
      if (key === 'datesort') {
        box.dataset.datesort = on ? '1' : '';
        keep(key, on ? '1' : null);
        render();
      } else {
        box.classList.toggle('list-no-' + key, !on);
        keep(key, on ? null : '0');
      }
    });
  });

  render();
})();
