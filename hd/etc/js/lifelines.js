/* m=LIFELINES: the family time line, drawn from the JSON of the page
   (lifelinesDisplay.ml). One row per person and one drawing of its life, a
   small column of the table or, extended, the whole screen (.ll-wide). The
   positions are percentages of the axis, from its first to its last decade:
   changing the width, the zoom or the paper needs no new drawing.
   The texts of the JSON are HTML, but the keys and the parameters of links. */
(() => {
  'use strict';

  const root = document.getElementById('lifelines');
  const data = JSON.parse(document.getElementById('lifelines-data').textContent);
  const persons = data.persons, words = data.t, center = persons[data.root];
  const table = root.querySelector('table'), tbody = table.tBodies[0];
  const axisBox = root.querySelector('.ll-axis');
  const slider = root.querySelector('.ll-year');
  const status = document.getElementById('ll-status');
  const more = document.getElementById('ll-more');
  const hide = document.getElementById('ll-hide');
  const unhide = document.getElementById('ll-unhide');
  const clear = document.getElementById('ll-clear');
  const card = document.getElementById('ll-card');
  const scroller = root.querySelector('.ll-scroll');
  const graph = document.getElementById('ll-graph');
  const dense = root.querySelector('[data-switch="dense"]');

  // Pixels per year of the extended time line; 0 fits it to the screen.
  const ZOOMS = [0, 6, 9, 14, 22, 34];
  const STEPS = [10, 20, 50, 100, 200, 500, 1000];
  const LABEL_WIDTH = 52;
  const MINUS = '\u2212';
  const STORE = 'gw-lifelines';

  const state = {
    spouses: true, collaterals: true, kinship: true, occupations: true,
    wide: false, dense: false, zoom: 0,
  };
  try {
    Object.assign(state, JSON.parse(localStorage.getItem(STORE)));
  } catch (e) { /* no storage */ }

  let axis = { min: 0, max: 1 };
  let shown = [];       // ranks in [persons], sorted by birth, the undated last
  let rows = new Map(); // rank in [persons] -> { tr, index }
  const hidden = new Set(); // ranks of the persons hidden one by one
  let selected = null;
  let year = null;

  /* --- Lives --- */

  // [life]: birth at the earliest, at the latest, death at the earliest, at the
  // latest; the first and the last are null without bound.
  const begin = (p) => p.life[0] ?? p.life[1];
  const end = (p) => p.life[3] ?? p.life[2];
  const born = (p) => (begin(p) + p.life[1]) / 2;
  const isBirthSure = (p) => p.life[0] === p.life[1];
  const met = (p, q) => begin(p) <= end(q) && begin(q) <= end(p);
  const surelyMet = (p, q) => p.life[1] <= q.life[2] && q.life[1] <= p.life[2];

  /* --- DOM --- */

  function el(tag, cls, html) {
    const e = document.createElement(tag);
    if (cls) e.className = cls;
    if (html) e.innerHTML = html;
    return e;
  }
  function svg(tag, attrs) {
    const e = document.createElementNS('http://www.w3.org/2000/svg', tag);
    Object.entries(attrs).forEach(([k, v]) => e.setAttribute(k, v));
    return e;
  }
  function link(href, html, title) {
    const a = el('a', '', html);
    a.href = data.prefix + href;
    if (title) a.title = title;
    return a;
  }
  const plain = (html) => el('div', '', html).textContent;
  const x = (y) => (y - axis.min) / (axis.max - axis.min) * 100;
  const pct = (n) => n.toFixed(3) + '%';
  // The parameters of a person, numbered for the tools taking several.
  const numbered = (a, n) => a.replace(/(^|&)(\w+)=/g, `$1$2${n}=`);
  const signed = (n) => (n < 0 ? MINUS + -n : String(n));

  /* --- Rows --- */

  function span(cls, from, to) {
    const e = el('span', cls);
    e.style.left = pct(from);
    e.style.width = pct(to - from);
    return e;
  }

  function lifeBar(p) {
    const from = begin(p), to = end(p);
    const part = (y) => (to > from ? (y - from) / (to - from) * 100 : 0);
    const bar = el('button', `ll-life ll-${p.s}`);
    bar.type = 'button';
    bar.tabIndex = -1;
    bar.style.left = pct(x(from));
    bar.style.width = pct(x(to) - x(from));
    bar.classList.toggle('ll-alive', p.alive);
    bar.classList.toggle('ll-hatched', p.life[1] > from || p.life[2] < to);
    bar.classList.toggle('ll-open-start', p.life[0] === null);
    bar.classList.toggle('ll-open-end', p.life[3] === null);
    bar.setAttribute('aria-label', plain(`${p.n} ${p.dates}, ${p.rel}`));
    bar.append(span('ll-sure', part(p.life[1]), to > from ? part(p.life[2]) : 100));
    return bar;
  }

  const eventTitle = (e) => e.label + (e.spouse ? ` &amp; ${e.spouse}` : '');
  const eventText = (e) => [eventTitle(e), e.date, e.place].filter(Boolean).join(', ');

  // The marks of a same month are drawn as one, so are the death and the burial:
  // a union before a birth, a birth before another event.
  function marks(p) {
    const order = 'ucdo';
    const groups = new Map();
    p.ev.forEach((e) => {
      if (e.at === null || e.kind === 'b' || e.at < axis.min || e.at > axis.max) return;
      const key = e.kind === 'd' ? 'd' : Math.round(e.at * 12);
      groups.set(key, [...(groups.get(key) || []), e]);
    });
    return [...groups.values()].map((events) => {
      events.sort((a, b) => order.indexOf(a.kind) - order.indexOf(b.kind));
      const mark = el('span', `ll-mark ll-mark-${events[0].kind}`);
      mark.classList.toggle('ll-unsure', !events[0].exact);
      mark.style.left = pct(x(events[0].at));
      mark.dataset.tip = events.map(eventText).join('<br>');
      return mark;
    });
  }

  function timeCell(p) {
    const td = el('td', 'll-time');
    if (!p.life) return td;
    td.append(lifeBar(p));
    p.un.forEach(([from, to, exact]) => {
      const union = span('ll-union', x(from), x(to));
      union.classList.toggle('ll-unsure', !exact);
      td.append(union);
    });
    td.append(...marks(p), el('span', 'll-age'));
    return td;
  }

  // Years counted from the birth of the central person, its year 0; those
  // after its death from its death, with a plus.
  function relativeYear(y) {
    if (y === null || center.by === null) return ['', ''];
    if (center.dy !== null && y > center.dy) {
      const n = y - center.dy;
      return [`+${n}`, words.after.replace('%s', n)];
    }
    return [signed(y - center.by), ''];
  }

  // The icons of the buttons which show the spouses and the collaterals.
  function kindIcon(p) {
    const icon = p.sp !== null ? 'fa-user-group' : p.col ? 'fa-people-group' : '';
    return icon && `<i class="fa ${icon} fa-xs" aria-hidden="true"></i>`;
  }

  // For a wizard, the dates link to the form of the person.
  function datesOf(p) {
    if (!data.wizard || !p.a) return el('span', '', p.dates);
    return link(`m=MOD_IND&${p.a}`, p.dates || '\u2026', words.modify);
  }

  function personRow(p) {
    const tr = el('tr');
    const cell = (cls, content, title) => {
      const td = el('td', cls);
      td.append(content);
      if (title) td.title = title;
      tr.append(td);
    };
    const since = relativeYear(p.by)[0] || '\u2026';
    cell('ll-num ll-not-dense', p.a && p !== center
      ? link(`m=LIFELINES&${p.a}&v=${data.degree}`, since,
        words.center.replace('%s', plain(p.n)))
      : since);
    cell('ll-num ll-in-table ll-large small', el('span', '', p.age));
    cell('ll-num ll-in-table ll-large', ...relativeYear(p.dy));
    const name = el('th', 'll-name ll-not-dense');
    name.scope = 'row';
    const person = p.a ? link(p.a, p.n, p.key) : el('span', '', p.n);
    person.classList.add(`${p.s}-underline`);
    const dates = datesOf(p);
    dates.classList.add('ll-in-table', 'ms-2');
    name.append(el('span', 'll-kind', kindIcon(p)), person, dates);
    tr.append(name);
    cell('ll-rel ll-in-table ll-large', p.a && p !== center && center.a
      ? link(`m=R&et=S&spouse=on&${center.a}&${numbered(p.a, 1)}`, p.rel, words.kinship)
      : el('span', '', p.rel));
    tr.append(timeCell(p));
    cell('ll-occ ll-in-table ll-large small', el('span', '', p.occ));
    if (p === center) tr.classList.add('ll-center');
    return tr;
  }

  const isShown = (i) => {
    const p = persons[i];
    return p === center || ((state.spouses || p.sp === null)
      && (state.collaterals || !p.col) && !hidden.has(i));
  };

  function setAxis() {
    const lives = shown.map((i) => persons[i]).filter((p) => p.life);
    const from = Math.min(...lives.map(begin), data.today);
    const to = Math.max(...lives.map(end));
    axis = lives.length
      ? { min: Math.floor(from / 10) * 10, max: Math.ceil((to + 1) / 10) * 10 }
      : { min: Math.floor(data.today / 10) * 10, max: Math.ceil(data.today / 10) * 10 };
    slider.min = axis.min;
    slider.max = axis.max;
    slider.value = year ?? center.by ?? axis.min;
  }

  function render() {
    closeCard();
    shown = persons.map((_, i) => i).filter(isShown);
    setAxis();
    rows = new Map();
    let undated = true;
    const body = document.createDocumentFragment();
    shown.forEach((i, index) => {
      if (undated && !persons[i].life) {
        undated = false;
        const tr = el('tr', 'll-undated');
        const th = el('th', 'bg-body-tertiary small', words.undated);
        th.colSpan = 7;
        th.scope = 'colgroup';
        tr.append(th);
        body.append(tr);
      }
      const tr = personRow(persons[i]);
      tr.dataset.rank = i;
      rows.set(i, { tr, index });
      body.append(tr);
    });
    tbody.replaceChildren(body);
    const first = tbody.querySelector('.ll-life');
    if (first) first.tabIndex = 0;
    if (!rows.has(selected)) selected = null;
    setGraph();
    update();
    drawAxis();
  }

  /* --- Axis and links --- */

  function ticks() {
    const width = axisBox.clientWidth || 1, years = axis.max - axis.min;
    const step = STEPS.find((s) => s / years * width >= LABEL_WIDTH) || years;
    const list = [];
    for (let y = Math.ceil(axis.min / step) * step; y < axis.max; y += step) list.push(y);
    return list;
  }

  // The names are hidden only when the rows with their names need a scroll.
  function drawAxis() {
    root.classList.remove('ll-dense');
    const isTall = state.wide && scroller.scrollHeight > scroller.clientHeight;
    root.classList.toggle('ll-dense', isTall && state.dense);
    dense.hidden = !isTall;
    axisBox.replaceChildren(...ticks().map((y) => {
      const since = center.by === null ? '' : `<br>${signed(y - center.by)}`;
      const tick = el('span', 'll-tick', y + since);
      tick.style.left = pct(x(y));
      return tick;
    }));
    drawLinks();
  }

  // Over the rows of the extended time line, which have the same height: the
  // years, under the lives, and the lines of the selected person, from the
  // parents to the birth of a child and between spouses. They are bridges over
  // the lives between their two ends, cut on both sides of the line.
  function drawLinks() {
    tbody.querySelectorAll('.ll-links').forEach((box) => box.remove());
    const host = tbody.querySelector('.ll-time');
    const count = shown.filter((i) => persons[i].life).length;
    if (!state.wide || !host || !count) return;
    const layer = (cls) => {
      const box = svg('svg', { class: `ll-links ${cls}`, 'aria-hidden': 'true' });
      box.style.setProperty('--ll-count', count);
      host.prepend(box);
      return box;
    };
    const bridges = layer('ll-bridges'), years = layer('');
    const line = (box, cls, at, from, to) => box.append(svg('line', {
      class: cls, x1: pct(x(at)), x2: pct(x(at)),
      y1: pct(from / count * 100), y2: pct(to / count * 100),
    }));
    ticks().forEach((y) => line(years, 'll-grid', y, 0, count));
    const isDrawn = (i) => rows.has(i) && persons[i].life;
    const joins = [];
    const join = (cls, at, i, j) => joins.push([cls, at, rows.get(i).index, rows.get(j).index]);
    shown.filter(isDrawn).forEach((i) => {
      const p = persons[i];
      [[p.pa, ''], [p.ap, 'll-adopted']].forEach(([list, cls]) => {
        const parents = list.filter(isDrawn);
        if (!parents.length || ![i, ...parents].includes(selected)) return;
        const distance = (j) => Math.abs(rows.get(j).index - rows.get(i).index);
        join(cls, born(p), i, parents.reduce((a, b) => (distance(b) > distance(a) ? b : a)));
      });
    });
    if (isDrawn(selected)) {
      persons[selected].un.forEach(([from, , , j]) => {
        if (isDrawn(j)) join('', from, selected, j);
      });
    }
    joins.forEach(([, at, i, j]) => {
      for (let k = Math.min(i, j) + 1; k < Math.max(i, j); k += 1) {
        const p = persons[shown[k]];
        if (begin(p) <= at && at <= end(p)) line(bridges, 'll-gap', at, k + .12, k + .88);
      }
    });
    joins.forEach(([cls, at, i, j]) => {
      line(bridges, `ll-link ${cls}`, at, i + .5, j + .5);
    });
  }

  // The graph of the shown persons and of no other one. Each comes after its
  // parents, before its spouses and its children: fewer lines cross.
  function setGraph() {
    const named = shown.filter((i) => persons[i].a);
    graph.hidden = named.length < 2;
    graph.classList.toggle('disabled', named.length > data.max_graph);
    if (named.length > data.max_graph) return;
    const left = new Set(shown), list = [];
    const visit = (i) => {
      if (!left.delete(i)) return;
      const p = persons[i];
      p.pa.concat(p.ap).forEach(visit);
      if (p.a) list.push(p);
      p.un.forEach(([, , , j]) => visit(j));
      shown.forEach((j) => {
        if (persons[j].pa.concat(persons[j].ap).includes(i)) visit(j);
      });
    };
    [data.root, ...shown].forEach(visit);
    graph.href = `${data.prefix}m=RLM&only=on${state.spouses ? '' : '&sp=0'}&${list
      .map((p, i) => numbered(p.a, i + 1) + (p === center ? `&t${i + 1}=*` : '')).join('&')}`;
  }

  /* --- Selected person and year --- */

  // [forms]: singular and plural.
  const count = (forms, n, total) => forms[n > 1 ? 1 : 0]
    .replace('%s', n).replace('%s', total);

  function update() {
    const p = selected === null ? null : persons[selected];
    const framed = p || center;
    if (framed.life) {
      table.style.setProperty('--ll-left', pct(x(begin(framed))));
      table.style.setProperty('--ll-width', pct(x(end(framed)) - x(begin(framed))));
    } else table.style.setProperty('--ll-width', '0%');
    table.classList.toggle('ll-framed', !!framed.life);
    root.classList.toggle('ll-has-year', year !== null);
    if (year !== null) table.style.setProperty('--ll-at', pct(x(year)));
    let sure = 0, unsure = 0, others = 0;
    rows.forEach(({ tr }, i) => {
      const q = persons[i];
      const badge = tr.querySelector('.ll-age');
      let isFar = false, age = '';
      if (year !== null) {
        const isSure = q.life && q.life[1] < year + 1 && q.life[2] >= year;
        const isMaybe = q.life && begin(q) < year + 1 && end(q) >= year;
        if (isSure) sure += 1;
        else if (isMaybe) unsure += 1;
        isFar = !isSure && !isMaybe;
        if (!isFar) {
          age = q.by === null ? '?'
            : (isBirthSure(q) ? '' : '~') + (year - q.by) + (isSure ? '' : ' ?');
        }
      } else if (p && p.life && i !== selected) {
        others += 1;
        if (q.life && surelyMet(p, q)) sure += 1;
        isFar = !q.life || !met(p, q);
      }
      if (badge) badge.textContent = age;
      tr.classList.toggle('ll-far', isFar);
      tr.classList.toggle('ll-selected', i === selected);
      tr.querySelector('.ll-life')?.setAttribute('aria-pressed', i === selected);
    });
    let text = `${shown.length} ${words.persons}`;
    if (year !== null) {
      text = `<strong>${year}</strong> \u2014 ${count(words.living, sure, shown.length)}`
        + (unsure ? `, ${count(words.uncertain, unsure)}` : '');
    } else if (p) {
      text = `<strong>${p.n}</strong> ${p.dates}`
        + (p.life ? ` \u2014 ${count(words.contemporaries, sure, others)}` : '');
    }
    status.innerHTML = text;
    more.hidden = year !== null || !p;
    hide.hidden = more.hidden || p === center;
    clear.hidden = year === null && !p;
    slider.setAttribute('aria-valuetext', plain(text));
  }

  function select(i) {
    closeCard();
    selected = i;
    year = null;
    update();
    drawLinks();
  }

  function setYear(y) {
    year = y;
    update();
  }

  function setHidden() {
    unhide.hidden = !hidden.size;
    unhide.textContent = count(words.hidden, hidden.size);
    render();
  }

  function hidePerson(i) {
    if (i === null || persons[i] === center) return;
    hidden.add(i);
    setHidden();
  }

  /* --- Card of the selected person --- */

  function eventRow(e, i) {
    const tr = el('tr');
    const td = el('td');
    if (e.to !== null && e.to !== i && rows.has(e.to)) {
      const button = el('button', 'btn btn-link p-0 text-start align-baseline', eventTitle(e));
      button.type = 'button';
      button.dataset.to = e.to;
      td.append(button);
    } else td.innerHTML = eventTitle(e);
    if (e.place) td.append(' ', el('span', 'small text-body-secondary', e.place));
    tr.append(el('td', 'text-nowrap pe-2', e.date), td);
    return tr;
  }

  // The events are given in their order, then the births of the children; an
  // undated one stays after the previous one.
  function sortedEvents(p) {
    let last = -Infinity;
    return p.ev.map((e) => ({ e, at: (last = e.at ?? last) }))
      .sort((a, b) => a.at - b.at).map(({ e }) => e);
  }

  function fillCard(p) {
    const title = el('h2', 'h6 mb-1');
    title.id = 'll-card-name';
    title.append(p.a ? link(p.a, p.n, p.key) : el('span', '', p.n), ' ', datesOf(p));
    const body = [title, el('p', 'mb-1', [p.rel, p.age].filter(Boolean).join(', '))];
    if (p.occ) body.push(el('p', 'mb-1 small', p.occ));
    if (p.ev.length) {
      const events = el('div', 'll-events'), list = el('table');
      list.append(...sortedEvents(p).map((e) => eventRow(e, selected)));
      events.append(list);
      body.push(events);
    }
    card.classList.toggle('ll-card-wide', p.ev.length > 8);
    card.lastElementChild.replaceChildren(...body);
  }

  // Beside the life, after its end or before its beginning, else under or over
  // it, so as not to cover it. Placed in the scrolled box, the card follows its
  // row; it stays in the visible part, or it would add a scrollbar.
  function openCard() {
    const GAP = 12;
    const row = rows.get(selected).tr;
    const host = scroller.getBoundingClientRect();
    const top = GAP + (state.wide ? axisBox.parentElement.getBoundingClientRect().bottom : 0);
    const bottom = (state.wide ? host.bottom : window.innerHeight) - GAP;
    fillCard(persons[selected]);
    card.style.maxHeight = `${bottom - top}px`;
    card.setAttribute('open', '');
    const box = card.getBoundingClientRect();
    const life = (row.querySelector('.ll-life') || row).getBoundingClientRect();
    const right = Math.min(host.right, document.documentElement.clientWidth);
    let left = life.right + GAP, y = life.top;
    if (left + box.width > right) left = life.left - GAP - box.width;
    if (left < host.left) {
      left = Math.max(host.left, Math.min(life.left, right - GAP - box.width));
      y = life.bottom + GAP;
      if (y + box.height > bottom) y = life.top - GAP - box.height;
    }
    y = Math.max(top, Math.min(y, bottom - box.height));
    card.style.left = `${left - host.left + scroller.scrollLeft}px`;
    card.style.top = `${y - host.top + scroller.scrollTop}px`;
    card.querySelector('.btn-close').focus({ preventScroll: true });
  }

  function closeCard() {
    if (!card.open) return;
    const hadFocus = card.contains(document.activeElement);
    card.removeAttribute('open');
    if (hadFocus) rows.get(selected)?.tr.querySelector('.ll-life')?.focus({ preventScroll: true });
  }

  const toggleCard = () => (card.open ? closeCard() : openCard());

  /* --- Options --- */

  function apply() {
    root.classList.toggle('ll-wide', state.wide);
    root.classList.toggle('ll-no-kinship', !state.kinship);
    root.classList.toggle('ll-no-occupations', !state.occupations);
    const px = ZOOMS[state.zoom] || 0;
    root.style.setProperty('--ll-px', px);
    root.style.setProperty('--ll-years', axis.max - axis.min);
    root.classList.toggle('ll-zoomed', state.wide && px > 0);
    root.querySelectorAll('[data-switch]').forEach((b) => {
      const isOn = state[b.dataset.switch];
      b.querySelector('span').textContent = isOn ? b.dataset.off : b.dataset.on;
    });
    root.querySelectorAll('[data-zoom]').forEach((b) => {
      b.disabled = !((state.zoom + Number(b.dataset.zoom)) in ZOOMS);
    });
    try {
      localStorage.setItem(STORE, JSON.stringify(state));
    } catch (e) { /* no storage */ }
  }

  function change(key, value) {
    state[key] = value;
    closeCard();
    if (key === 'spouses' || key === 'collaterals') render();
    apply();
    drawAxis();
  }

  /* --- Events --- */

  root.addEventListener('click', (e) => {
    const b = e.target.closest('[data-switch], [data-zoom]');
    if (!b) return;
    if (b.dataset.switch) change(b.dataset.switch, !state[b.dataset.switch]);
    else change('zoom', state.zoom + Number(b.dataset.zoom));
  });

  // A first click selects a person, a second one opens its card.
  tbody.addEventListener('click', (e) => {
    const tr = e.target.closest('tr[data-rank]');
    if (!tr || e.target.closest('a')) return;
    const i = Number(tr.dataset.rank);
    if (i === selected && year === null) toggleCard();
    else select(i);
  });
  more.addEventListener('click', toggleCard);

  card.addEventListener('click', (e) => {
    if (e.target.closest('.btn-close')) closeCard();
    const to = e.target.closest('[data-to]')?.dataset.to;
    if (!to) return;
    select(Number(to));
    rows.get(selected).tr.scrollIntoView({ block: 'nearest', behavior: 'instant' });
    openCard();
  });

  tbody.addEventListener('focusin', (e) => {
    if (!e.target.matches('.ll-life')) return;
    tbody.querySelectorAll('.ll-life[tabindex="0"]').forEach((b) => { b.tabIndex = -1; });
    e.target.tabIndex = 0;
  });

  // Up and down go to the previous and to the next life, Delete hides one.
  const bars = () => [...tbody.querySelectorAll('.ll-life')];
  tbody.addEventListener('keydown', (e) => {
    if (!e.target.matches('.ll-life')) return;
    const at = bars().indexOf(e.target);
    if (e.key === 'ArrowUp') bars()[at - 1]?.focus();
    else if (e.key === 'ArrowDown') bars()[at + 1]?.focus();
    else if (e.key === 'Delete') {
      hidePerson(Number(e.target.closest('tr').dataset.rank));
      bars()[at]?.focus();
    } else return;
    e.preventDefault();
  });
  hide.addEventListener('click', () => hidePerson(selected));
  unhide.addEventListener('click', () => {
    hidden.clear();
    setHidden();
  });

  // A title only for an occupation cut to its column.
  tbody.addEventListener('mouseover', (e) => {
    const cell = e.target.closest('.ll-occ');
    if (cell) cell.title = cell.scrollWidth > cell.clientWidth ? cell.textContent : '';
  });

  slider.addEventListener('input', () => setYear(Number(slider.value)));
  slider.addEventListener('keydown', (e) => {
    const step = { ArrowLeft: -10, ArrowDown: -10, ArrowRight: 10, ArrowUp: 10 }[e.key];
    if (!step || !e.shiftKey) return;
    e.preventDefault();
    slider.value = Number(slider.value) + step;
    setYear(Number(slider.value));
  });

  clear.addEventListener('click', () => select(null));
  document.addEventListener('keydown', (e) => {
    if (e.key !== 'Escape' || e.defaultPrevented) return;
    if (card.open) closeCard();
    else if (year !== null || selected !== null) select(null);
    else if (state.wide) change('wide', false);
  });

  // The events only: the lives have their card. The element is the first
  // argument of [title] in Bootstrap 5.3.8, [this] before.
  if (window.bootstrap) new bootstrap.Tooltip(tbody, {
    selector: '.ll-mark',
    trigger: 'hover',
    animation: false,
    html: true,
    customClass: 'll-tip',
    title(e) { return (e || this).dataset.tip; },
  });

  const degree = document.getElementById('v');
  degree.max = data.max_degree;
  degree.value = data.degree;
  render();
  apply();
  const observer = new ResizeObserver(drawAxis);
  observer.observe(axisBox);
  observer.observe(scroller);
})();
