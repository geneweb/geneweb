/**
 * communes_fr.js — the communes of France (base variable
 * datalist_communes_fr), from the table data/communes-fr.tsv, completed before
 * 1943 by data/communes-fr-old.tsv, whose headers describe the columns:
 * window.CommunesFr, used by the book of places (upddata.js) and the cards of
 * the places on the page of a person (js.txt), and the place fields of the
 * update forms. For these, it completes the adapter of place_input.js for
 * autocomplete.js with suggest, mark, note and detail, and colours the place
 * typed, its subplace apart:
 *
 *   green    written as in the table, and of the year of the event if known
 *   orange   a commune written otherwise, or under a name of another time: its
 *            official names are offered below
 *   nothing  not in the tables: a place abroad, a parish, a commune which
 *            disappeared before 1943 in a department that is not in the second
 *
 * The official name of a place is "commune (department)", or as the base
 * writes it (communes_fr_format: "commune, department, region, France"), with
 * any name that the department had in the years of the commune, and any name of
 * its region, whose years are not checked. Paris and its districts
 * are without department. With the short names (communes_fr_short), a commune
 * without homonym is too: among those of today for a commune of today, among
 * all of them for a former one.
 *
 * The year is the one of the date beside the place. A name of another time is
 * told only when the tables have one of that time: they know the names of the
 * communes since 1943, or 1790 in the departments of the second one, and those
 * of the departments since 1790, so that an older date is not checked. For a
 * commune re-established later, it is the one which held it meanwhile.
 */
;(function () {
  'use strict';

  const conf = window.COMMUNES_FR;
  if (!conf) return;

  const MAX_SUGGESTED = 30;   // per column
  const MAX_OFFERED = 6;
  const MAX_GAP = 50;         // years
  const straight = s => s.replace(/’/g, "'");
  const typographic = s => s.replace(/'/g, '’');
  const fold = s => window.GenewebAutocomplete.util.fold(s);

  /** The names in the format of the base (communes_fr_format): a text where
      the words commune, department and region are replaced. */
  const FORMAT = ['commune', 'department'].every(w => new RegExp(`\\b${w}\\b`).test(conf.format))
    ? conf.format : 'commune (department)';
  const INVERTED = FORMAT.search(/\bdepartment\b/) < FORMAT.search(/\bcommune\b/);
  const REGION = /\bregion\b/.test(FORMAT);
  const without = (format, word) => format
    .replace(new RegExp(` *\\(${word}\\)|, *${word}\\b|\\b${word}, *`), '');
  // By the words present: "dr", "d", "r" and ""
  const PARTS = {};
  for (const dept of ['d', '']) {
    for (const region of ['r', '']) {
      let format = dept ? FORMAT : without(FORMAT, 'department');
      if (!region) format = without(format, 'region');
      PARTS[dept + region] = format.split(/\b(commune|department|region)\b/);
    }
  }
  const partsOf = (dept, region) => PARTS[(dept ? 'd' : '') + (region && REGION ? 'r' : '')];
  const write = (commune, department, region) => {
    const words = { commune, department, region };
    return partsOf(department, region).map((t, i) => i % 2 ? words[t] : t).join('');
  };
  // Each of them as a pattern, to read the commune in a name
  const READ = [...new Set(Object.values(PARTS).map(parts => '^' + parts.map((t, i) =>
    !(i % 2) ? t.replace(/[.*+?^${}()|[\]\\]/g, '\\$&') : t === 'commune' ? '(.+)' : '.+').join('') + '$'))]
    .map(re => new RegExp(re));

  // ---- slips: spellings read only to offer the official one, never valid ----

  const ROMAN = ['i', 'ii', 'iii', 'iv', 'v', 'vi', 'vii', 'viii', 'ix', 'x',
    'xi', 'xii', 'xiii', 'xiv', 'xv', 'xvi', 'xvii', 'xviii', 'xix', 'xx'];
  const CITY = '(paris|lyon|marseille)';
  const NTH = '(\\d{1,2}|[ivx]+) ?(?:er|e|eme|ieme)?(?: arr[a-z]*)?';
  const DISTRICT = new RegExp(
    `^${CITY} ${NTH}(?: (?:paris|rhone|bouches du rhone)(?: .*)?)?$`);
  const DISTRICT_FIRST = new RegExp(`^${NTH} (?:de )?${CITY}$`);
  // Their postcodes and INSEE codes: 75016 or 75116, 69003 or 69383
  const CODE = '(?:75[01]|690|6938|13[02])(\\d\\d?)';
  const DISTRICT_CODE = new RegExp(`^${CITY} ${CODE}(?: .*)?$`);

  /** "paris xvi", "paris 16eme arr", "16e paris", "paris 75016" → "paris 16e". */
  function district(key) {
    const m = DISTRICT.exec(key) || DISTRICT_CODE.exec(key);
    const first = !m && DISTRICT_FIRST.exec(key);
    if (!m && !first) return key;
    const [city, nth] = m ? [m[1], m[2]] : [first[2], first[1]];
    const n = +nth || ROMAN.indexOf(nth) + 1;
    return n ? `${city} ${n}${n === 1 ? 'er' : 'e'}` : key;
  }

  /** "St Malo, Ille et Vilaine" → "saint malo ille et vilaine". */
  const wordsOf = folded => folded
    .replace(/\bs\/ ?/g, 'sur ').replace(/[(),.]/g, ' ')
    .replace(/\bste\b/g, 'sainte').replace(/\bst\b/g, 'saint').replace(/\blez\b/g, 'les')
    .replace(/ +/g, ' ').trim();
  const words = s => wordsOf(fold(s));

  /** The terms of a place, the commune before its department, without country
      nor code but those of a district. */
  const termsOf = s => {
    const terms = s.split(/[,()]/).map(t => t.trim())
      .filter(t => t && !/^france$/i.test(t)
        && (!/^\d{5}$/.test(t) || new RegExp(`^${CODE}$`).test(t)));
    return INVERTED && !s.includes('(') ? terms.reverse() : terms;
  };

  // ---- the table ----

  const prefixOf = code => code.slice(0, code >= '97' ? 3 : 2);
  // The end of a period is excluded: 1972-01-01 → 1971
  const lastYear = until => until.slice(0, 4) - (until.endsWith('-01-01') ? 1 : 0);
  const codes = s => s ? s.split(';') : [];
  const isParis = name => /^Paris( \d|$)/.test(name);
  const within = (spans, from, to) => spans.filter(([first, last]) => first <= to && last >= from);
  /** The part of the spans in these years. */
  const clip = (spans, from, to) => within(spans, from, to)
    .map(([first, last]) => [Math.max(first, from), Math.min(last, to)]);
  const end = spans => Math.max(...spans.map(([, last]) => last));

  const isAbroad = r => r.kind === 'E';
  // The old table has only the department of a commune without INSEE code
  const insee = r => r.code.length === 5 ? 'Insee ' + r.code : '';
  const keyOf = r => insee(r) ? r.code : `${r.code} ${r.name}`;

  /** The spans by first year, joined when less than some years apart. */
  const joined = (spans, gap) => [...spans].sort((a, b) => a[0] - b[0])
    .reduce((all, [first, last]) => {
      const previous = all.at(-1);
      if (previous && first < previous[1] + gap) previous[1] = Math.max(previous[1], last);
      else all.push([first, last]);
      return all;
    }, []);
  // A name still in use is accepted too in a gap shorter than MAX_GAP, an
  // annexation (Moselle, 1871-1919); Paris, named so until 1795 and from 1968,
  // was the Seine between
  const lasting = spans => spans.some(([, last]) => last === Infinity)
    ? joined(spans, MAX_GAP) : spans;
  /** The spans without the years of another. */
  const minus = (spans, [from, to]) => spans.flatMap(([first, last]) =>
    [[first, Math.min(last, from)], [Math.max(first, to), last]].filter(([a, b]) => a < b));

  let groups = null;    // name of commune → { name, rows }, once loaded
  let edition = '';     // of the COG: "2026"
  // Prefix of the codes → names { name, key, own, spans }: the years when it was
  // the official one, and when it is accepted
  let depts, regions;
  let moved;            // keyOf → those of its department, when it was in another

  /**
   * Reads the tables, the old one last. The places of a commune are only made
   * when it is asked for (placesOf), and the search by another spelling only
   * when needed (byKey), so that the names written as in the table are known at
   * once.
   */
  function parse([text, old]) {
    edition = /géographique (\d{4})/.exec(text.slice(0, 300))?.[1] ?? '';
    const names = { D: new Map(), R: new Map() };
    const transfers = [];
    const read = new Map();
    const span = (first, last) => [+first || -Infinity, +last || Infinity];
    for (const table of [text, old]) {
      for (const line of table.split('\n')) {
        if (!line || line[0] === '#') continue;
        const f = line.split('\t');
        if (f[0] in names) {
          const all = names[f[0]];
          const own = all.get(f[1]) || new Map();
          own.set(f[2], [...own.get(f[2]) || [], span(f[3], f[4])]);
          all.set(f[1], own);
          continue;
        }
        if (f[0] === 'T') {
          transfers.push({ name: f[1], span: span(f[2], f[3]), codes: codes(f[4]) });
          continue;
        }
        const r = { code: f[0], name: f[1], postcodes: f[2] || '', since: f[3] || '',
          until: f[4] || '', current: f[5] || '', kind: f[6] || '' };
        const g = read.get(r.name);
        // The beginning of a name in force in 1943
        const known = table === old && !r.until
          && g?.rows.find(o => o.code === r.code && !o.since);
        if (known) known.since = r.since;
        else if (g) g.rows.push(r);
        else read.set(r.name, { name: r.name, rows: [r] });
      }
    }
    // The names of each department or region, the last first
    const named = (name, own) => ({ name, key: words(name), fold: fold(name),
      own, spans: lasting(own) });
    // The last one is accepted too since the end of the one before, for the
    // years spent abroad (Mont-Blanc until 1815, Savoie since 1860)
    const filled = ([last, ...former]) => {
      const before = end(former.flatMap(d => d.spans));
      const [from, to] = last.spans.at(-1);
      return [former.length && before + 1 < from
        ? { ...last, spans: [...last.spans.slice(0, -1), [before, to]] } : last, ...former];
    };
    const listed = all => new Map([...all].map(([prefix, own]) => [prefix, filled([...own]
      .map(([name, spans]) => named(name, spans))
      .sort((a, b) => end(b.spans) - end(a.spans)))]));
    depts = listed(names.D);
    regions = listed(names.R);
    // The communes of another department, which had only these of their prefix
    for (const t of transfers) {
      const prefix = prefixOf(t.codes[0]);
      depts.set(prefix, depts.get(prefix).filter(d => d.name !== t.name));
    }
    moved = new Map();
    for (const t of transfers) {
      const prefix = prefixOf(t.codes[0]);
      for (const c of t.codes) {
        const key = /^\d/.test(c) ? c : `${prefix} ${c}`;
        const names = moved.get(key) || depts.get(prefix);
        moved.set(key, [...names
          .map(d => ({ ...d, own: minus(d.own, t.span), spans: minus(d.spans, t.span) }))
          .filter(d => d.own.length), named(t.name, [t.span])]);
      }
    }
    groups = read;
  }

  const once = f => { let v; return () => v ??= f(); };

  /** Words of a name → the communes named so. */
  const byKey = once(() => {
    const keys = new Map();
    for (const g of groups.values()) {
      g.fold = fold(g.name);
      g.key = wordsOf(g.fold);
      const same = keys.get(g.key);
      if (same) same.push(g);
      else keys.set(g.key, [g]);
    }
    return keys;
  });

  /** INSEE code → its rows, the oldest first. */
  const byInsee = once(() => {
    const codes = new Map();
    for (const g of groups.values()) {
      for (const r of g.rows) {
        const same = codes.get(r.code);
        if (same) same.push(r);
        else codes.set(r.code, [r]);
      }
    }
    for (const rows of codes.values()) rows.sort((a, b) => a.since < b.since ? -1 : 1);
    return codes;
  });

  /** Code of today → the communes that it holds. */
  const byToday = once(() => {
    const codes = new Map();
    for (const g of groups.values()) {
      for (const r of g.rows) {
        for (const c of today(r)) {
          const same = codes.get(c);
          if (same) same.push([g, r]);
          else codes.set(c, [[g, r]]);
        }
      }
    }
    return codes;
  });

  /** The row at a date of a commune told by the field current of a row r: an
      INSEE code, or the name of one without code in the same department; the
      last one before, for a commune then interrupted. */
  function rowAt(c, date, r) {
    const rows = byInsee().get(c) || (groups.get(c)?.rows || [])
      .filter(h => h !== r && prefixOf(h.code) === prefixOf(r.code));
    return rows.find(h => h.since <= date && (!h.until || h.until > date))
      || rows.findLast(h => h.kind === 'I' && h.until <= date) || rows[0];
  }

  /** The codes today of a commune, or its name abroad: those of its last row,
      or of the communes which it joined. */
  function today(r) {
    if (r.today) return r.today;
    r.today = [r.code];
    const last = insee(r) ? byInsee().get(r.code).at(-1) : r;
    if (last !== r) r.today = today(last);
    else if (isAbroad(r)) r.today = [r.current];
    else if (r.until && r.current) {
      r.today = [...new Set(codes(r.current).flatMap(c => {
        const h = rowAt(c, r.until, r);
        return h ? today(h) : [c];
      }))];
    }
    return r.today;
  }

  /** The row telling the department of a commune: its own, or without code the
      one of the commune that it joined, if in the same department. */
  function homeOf(r) {
    if (insee(r) || isAbroad(r)) return r;
    const h = rowAt(codes(r.current)[0], r.until, r);
    return h && prefixOf(h.code) === prefixOf(r.code) ? homeOf(h) : r;
  }

  const yearsIn = r => [r.since ? +r.since.slice(0, 4) : -Infinity,
    r.until ? lastYear(r.until) : Infinity];

  /** The names of the department of a commune, whatever its years; without
      code, it was in the one of the commune holding it. */
  function namesOf(r) {
    const home = homeOf(r);
    return moved.get(keyOf(r)) || moved.get(keyOf(home)) || depts.get(prefixOf(home.code)) || [];
  }

  /** The names of the department of a commune in its years, the last first. */
  function deptsOf(r) {
    const [from, to] = yearsIn(r);
    const names = namesOf(r);
    const known = names.filter(d => within(d.spans, from, to).length)
      .sort((a, b) => end(clip(b.spans, from, to)) - end(clip(a.spans, from, to)));
    // Not the one which only has its first or last year, if another has more
    const longer = known.filter(d => clip(d.spans, from, to).some(([a, b]) => a < b));
    const own = longer.length ? longer : known;
    // A commune merged across the border of its department keeps both
    const merged = /^[DA]/.test(r.kind) && r.current ? (depts.get(prefixOf(r.current)) || []).slice(0, 1) : [];
    const all = own.length ? own : names.slice(0, 1);
    return [...all, ...merged.filter(d => all.every(o => o.name !== d.name))];
  }

  /** The only commune of its name, by its code of today: among those of today
      if any. */
  function isAlone(g, r) {
    const of = rows => new Set(rows.map(r => today(r)[0]));
    const inForce = of(g.rows.filter(r => !r.until));
    const same = inForce.size ? inForce : of(g.rows);
    return same.size === 1 && same.has(today(r)[0]);
  }

  /**
   * The places of the communes of a name, { name, dept, regions, rows, spans,
   * own, former, main }: one by department, or without it for Paris, its
   * districts and the short names; spans being the years when it is accepted,
   * and own when it was the official one; main for the last name of the
   * department. Sets r.places and r.depts too.
   */
  function placesOf(g) {
    if (g.places) return g.places;
    const own = new Map();
    for (const r of g.rows) {
      const [from, to] = yearsIn(r);
      r.depts = deptsOf(r);
      const alone = isParis(g.name) || (conf.short && isAlone(g, r));
      r.places = (alone ? [null] : r.depts).map(dept => {
        const key = dept?.name ?? '';
        const p = own.get(key) || { name: g.name, group: g, dept, rows: [], spans: [],
          own: [], regions: regions.get(prefixOf(r.code)) || [] };
        const years = spans => {
          const own = dept ? clip(spans, from, to) : [];
          return own.length ? own : [[from, to]];
        };
        p.rows.push(r);
        p.spans.push(...years(dept?.spans));
        p.own.push(...years(dept && lasting(dept.own)));
        own.set(key, p);
        return p;
      });
      r.places[0].main = true;
    }
    g.places = [...own.values()];
    g.places.forEach(p => { p.former = p.rows.every(r => r.until); });
    return g.places;
  }

  /** The name of a place, with the region named by one of the terms, else the
      one of these years, else the one of today. */
  function valueOf(p, years, terms = []) {
    const region = REGION && (p.regions.find(g => terms.includes(g.key))
      || (years && p.regions.find(g => within(g.spans, years.first, years.last).length))
      || p.regions[0]);
    return typographic(write(p.name, p.dept?.name, region?.name));
  }

  /** The place written so, whatever its region. */
  function find(value) {
    if (!groups) return null;
    const v = straight(value.trim());
    for (const re of READ) {
      const g = groups.get(re.exec(v)?.[1]);
      const p = g && placesOf(g).find(p => (REGION && p.regions.length ? p.regions : [null])
        .some(region => write(p.name, p.dept?.name, region?.name) === v));
      if (p) return p;
    }
    return null;
  }

  let loading = null;
  const fetched = url => fetch(url)
    .then(r => r.ok ? r.text() : Promise.reject(new Error(`${url}: ${r.status}`)));
  const load = () => loading ||= Promise.all(conf.urls.map(fetched)).then(parse)
    .catch(err => console.warn('communes_fr.js:', err.message));

  // ---- years ----

  /**
   * The years { first, last, label } of the date beside a place field, null
   * without year, in another calendar or before the departments: e_date3 for
   * e_place3, and pa1b for pa1b_pl (a person to create).
   */
  function yearsOf(input) {
    const date = input.id.replace(/^e_place/, 'e_date').replace(/_pl$/, '');
    const field = name => input.form?.elements.namedItem(`${date}_${name}`)?.value.trim() || '';
    const m = date !== input.id && /^([<>~?]?)(\d{4})p?$/.exec(field('yyyy'));
    if (!m || /[FH]/.test(field('cal'))) return null;
    const year = +m[2];
    const prec = { '<': 'before', '>': 'after' }[m[1]] || field('prec');
    const other = /^(oryear|yearint)$/.test(prec) && +field('oryear') || year;
    const last = prec === 'after' ? Infinity : Math.max(year, other);
    return last < 1790 ? null : {
      first: prec === 'before' ? -Infinity : year, last,
      label: other === year ? m[0] : `${year}–${other}`
    };
  }

  const isOf = (p, years) => !years || within(p.spans, years.first, years.last).length > 0;

  /** The places in some years of the communes that are the same today, those
      of the same name only if any. */
  function inYears(p, years) {
    const found = new Set(p.rows.flatMap(today).flatMap(c => byToday().get(c) || [])
      .flatMap(([g]) => placesOf(g)).filter(o => isOf(o, years)
        && o.rows.some(r => within([yearsIn(r)], years.first, years.last).length
          && today(r).some(c => p.rows.some(q => today(q).includes(c))))));
    const same = [...found].filter(o => o.name === p.name);
    return same.length ? same : [...found];
  }

  /**
   * What becomes of a commune after its row r, until a date or now: steps
   * { rows, date } with its next rows, and in the meantime those of the communes
   * holding it, or the name of a country.
   */
  function after(r, end = '') {
    const own = insee(r) ? byInsee().get(r.code) : [r];
    const next = own[own.indexOf(r) + 1];
    const on = (h, end) => h.until && (!end || h.until < end) ? after(h, end) : [];
    const steps = [];
    const held = r.until && r.until !== next?.since
      ? codes(r.current).map(c => rowAt(c, r.until, r) || c) : [];
    const [h] = held;
    const until = next?.since || end;
    // Held by a commune itself interrupted: by the one holding both
    if (held.length === 1 && h.until && h.until <= r.until) steps.push(...after(h, until));
    else if (held.length) {
      steps.push({ rows: held, date: r.until }, ...(held.length === 1 ? on(h, until) : []));
    }
    // By no one told: the commune holding it took its code later
    const date = held.length ? next?.since : r.until;
    if (next && (!end || date < end)) steps.push({ rows: [next], date }, ...on(next, end));
    return steps;
  }

  /** The place of a row, in the department of some years. */
  function placeOf(r, years) {
    placesOf(groups.get(r.name));
    return r.places.find(p => isOf(p, years)) || r.places[0];
  }

  /** The place, or the ones for it in these years when the table knows them;
      none for a commune then abroad. */
  function dated(p, years) {
    if (isOf(p, years)) return [p];
    // Those holding, in these years, the last of some rows ended before
    const holding = rows => {
      const ended = rows.filter(r => r.until && lastYear(r.until) < years.first)
        .sort((a, b) => a.until < b.until ? -1 : 1).at(-1);
      return ended && after(ended).findLast(({ date }) => date.slice(0, 4) <= years.last)
        ?.rows.filter(h => h.code).flatMap(h => dated(placeOf(h, years), years));
    };
    const held = holding(p.rows);
    if (held) return held;
    const others = inYears(p, years);
    if (others.length || p.rows.every(isAbroad)) return others;
    // Interrupted, then re-established under this name
    return holding(p.rows.flatMap(r => insee(r) ? byInsee().get(r.code) : [])) || [p];
  }

  /** The places of the list in these years: those which had their name then,
      before the ones renamed or merged since. */
  function uniq(list, years) {
    const named = new Set(list.map(p => p.group));
    return [...new Set(list.flatMap(p => dated(p, years)))]
      .sort((a, b) => named.has(b.group) - named.has(a.group) || a.former - b.former);
  }

  const joinText = (sep, ...texts) => texts.filter(Boolean).join(sep);
  const since = year => conf.since.replace('0', year);

  /** "depuis 1968", "jusqu’en 1967", "1871–1918, 1940–1944", without a first
      year until start, by default the one of the first communes; empty when
      always, as far as the tables know. */
  const period = (spans, start = 1800) => joined(spans, 2).map(([first, last]) =>
    last === Infinity ? first > start ? since(first) : ''
      : first <= start ? conf.until.replace('0', last)
        : first === last ? `${first}` : `${first}–${last}`)
    .filter(Boolean).join(', ');

  /** A line of texts and names, these at its odd places; its field now has the
      places of the names whose spans hold some of the years asked. */
  function line(years) {
    const parts = [''];
    parts.now = new Set();
    const text = t => { parts[parts.length - 1] += typographic(t); };
    const name = (n, spans) => {
      if (years && within(spans, years.first, years.last).length) parts.now.add(parts.length);
      parts.push(typographic(n), '');
    };
    return { parts, text, name,
      names: (all, sep, spans) => all.forEach((n, i) => { if (i) text(sep); name(n, spans); }) };
  }

  /** The rows of a commune, the oldest first: its successive names, and codes
      when it changed departments. */
  function lifeOf(r) {
    if (!insee(r)) return [r];
    const rows = [...byInsee().get(r.code)];
    const same = (a, b) => a.name === b.name && a.until && a.until === b.since
      && !a.kind && a.current.split(';').includes(b.code);
    for (let a; (a = groups.get(rows[0].name).rows.find(a => same(a, rows[0])));) {
      rows.unshift(...byInsee().get(a.code));
    }
    for (let b; (b = groups.get(rows.at(-1).name).rows.find(b => same(rows.at(-1), b)));) {
      rows.push(...byInsee().get(b.code));
    }
    return rows;
  }

  /** The names of a commune, and of those which held it: "Maizières –1847→
      Maizières-lès-Metz", "Algrange –1811→ Angevillers –1833→ Algrange". Of a
      single one, its years: "depuis 1833". */
  function namesLine(life, years) {
    const { parts, text, name, names } = line(years);
    const [first] = life;
    let last = first;
    const steps = after(first).filter(({ rows }) => {
      const same = rows.length === 1 && rows[0].name === last.name
        && (insee(last) || prefixOf(rows[0].code) === prefixOf(last.code));
      last = rows[0];
      return !same;
    });
    const year = first.since.slice(0, 4);
    const from = year > 1800 && year !== steps[0]?.date.slice(0, 4) ? since(year) : '';
    if (steps.length) {
      name(first.name, [[yearsIn(first)[0], lastYear(steps[0].date)]]);
      if (from) text(` (${from})`);
    } else text(from);
    steps.forEach(({ rows, date }, i) => {
      const spans = [[+date.slice(0, 4), lastYear(steps[i + 1]?.date || '9999')]];
      text(` –${date.slice(0, 4)}→ `);
      // The place to write today
      const now = i === steps.length - 1 && !life.includes(rows[0]);
      names(now ? [...new Set(rows.flatMap(h => h.code ? today(h) : [h]))]
        .map(c => byInsee().get(c)?.at(-1) || c).map(h => h.name ? valueOf(placeOf(h)) : h)
        : rows.map(h => h.name || h), ', ', spans);
    });
    return parts;
  }

  /**
   * The names of the department of a commune in its years, those of the same
   * years together: "Loire-Inférieure –1957→ Loire-Atlantique", those of an
   * annexation after the one that they interrupt: "Moselle (Lothringen
   * 1871–1918, 1940–1944)".
   */
  function deptsLine(life, years) {
    const own = new Map();
    for (const code of new Set(life.map(r => r.code))) {
      const rows = life.filter(r => r.code === code);
      const [from, to] = [yearsIn(rows[0])[0], yearsIn(rows.at(-1))[1]];
      for (const d of namesOf(rows[0])) {
        own.set(d.name, [...own.get(d.name) || [], ...clip(d.own, from, to)]);
      }
    }
    let all = [...own].flatMap(([name, spans]) => joined(spans, 2)
      .map(([first, last]) => ({ name, first, last, spans: [[first, last]] })));
    // The year when a name gives way to another is of both
    if (all.length > 1) all = all.filter(d => d.first < d.last);
    const inside = (a, b) => a !== b && a.first >= b.first && a.last <= b.last
      && (a.first > b.first || a.last < b.last);
    all.sort((a, b) => a.first - b.first || b.last - a.last);
    for (const a of all) {
      for (let b; (b = all.find(b => b !== a && b.name === a.name && b.first > a.last));) {
        const both = { first: a.first, last: b.last };
        const gap = c => c !== a && c !== b && c.first < b.first && c.last > a.last;
        if (b.first - a.last >= MAX_GAP || !all.filter(gap).every(c => inside(c, both))) break;
        a.last = b.last;
        a.spans.push(...b.spans);
        all.splice(all.indexOf(b), 1);
      }
    }
    // Several names of the same years are told once
    const texts = list => {
      const same = new Map();
      for (const d of list) {
        const key = d.spans.join();
        const e = same.get(key);
        if (e) e.names.push(d.name);
        else same.set(key, { ...d, names: [d.name] });
      }
      return [...same.values()];
    };
    const main = texts(all.filter(a => !all.some(b => inside(a, b))));
    const { parts, text, names } = line(years);
    const apart = (a, b) => a && b && b.first > a.last + 1;
    main.forEach((d, i) => {
      if (i) text(apart(main[i - 1], d) ? ', ' : ` –${d.first}→ `);
      names(d.names, '/', d.spans);
      const held = new Map();
      for (const e of texts(all.filter(a => inside(a, d)))) {
        const key = e.names.join('/');
        held.set(key, { names: e.names, spans: [...held.get(key)?.spans || [], ...e.spans] });
      }
      [...held.values()].forEach((e, k) => {
        text(k ? ', ' : ' (');
        names(e.names, '/', e.spans);
        text(' ' + period(e.spans, d.first));
      });
      if (held.size) text(')');
      else if (d.spans.length > 1 || apart(main[i - 1], d) || apart(d, main[i + 1])) {
        text(` (${period(d.spans, 1790)})`);
      }
    });
    return parts;
  }

  /** What tells a place from the others: its last department when it is written
      without, and its years. */
  const noteOf = p => joinText(' ',
    p.dept || isParis(p.name) ? '' : typographic(p.rows.at(-1).depts[0]?.name ?? ''), period(p.own));

  /**
   * The lines telling a place, each as its parts, the names at the odd ones:
   *   Paramé –1967→ Saint-Malo (Ille-et-Vilaine)
   *   Loire-Inférieure –1957→ Loire-Atlantique
   *   Insee 35213 · CP 35400
   * without its department when it only had the one of its name, or the one
   * given (none: "").
   */
  function linesOf(p, years, dept = p.dept?.name ?? '') {
    const r = p.rows.find(r => !r.until) || p.rows.reduce((a, b) => b.until > a.until ? b : a);
    const life = lifeOf(r);
    const depts = isParis(p.name) ? [''] : deptsLine(life, years);
    const postcodes = codes(r.postcodes || insee(r) && byInsee().get(r.code).at(-1).postcodes).join(', ');
    return [namesLine(life, years), depts.join('') === typographic(dept) ? [''] : depts,
      [joinText(' · ', insee(r), postcodes && 'CP ' + postcodes)]].filter(l => l.join(''));
  }
  const detailOf = p => linesOf(p).map(l => l.join('')).join('\n');

  // ---- other spellings ----

  /** The place of a commune in the department, by its name, even of another
      time, or number, or in the region, of a word; its last one without word. */
  function placeIn(g, r, word) {
    placesOf(g);
    if (!word || word === prefixOf(r.code).toLowerCase()) return r.places[0];
    const d = r.depts.findIndex(d => d.key === word);
    if (d >= 0) return r.places[d] || r.places[0];
    return [depts, regions].some(l => l.get(prefixOf(r.code))?.some(n => n.key === word))
      ? r.places[0] : null;
  }
  const allIn = (gs, word) => (gs || []).flatMap(g => g.rows.map(r => placeIn(g, r, word)))
    .filter(Boolean);

  /** The places of a term, the next one telling the department or the region.
      Without a next one, all those of this name for the only term of a value,
      and only Paris after other terms. */
  function exact(terms, i) {
    const key = words(terms.slice(i).join(' '));
    const paris = district(key);
    if (paris !== key) return allIn(byKey().get(paris));
    const [name, dept] = terms.slice(i, i + 2).map(words);
    const found = allIn(byKey().get(name), dept);
    if (dept) return found;
    if (i) return found.filter(p => isParis(p.name));
    if (found.length) return found;
    // "saint malo ille et vilaine"
    const w = name.split(' ');
    for (let k = w.length - 1; k; k--) {
      const cut = allIn(byKey().get(w.slice(0, k).join(' ')), w.slice(k).join(' '));
      if (cut.length) return cut;
    }
    return [];
  }

  /** Number of letters added, removed, replaced or swapped, Infinity if more
      than max. */
  function distance(a, b, max) {
    if (Math.abs(a.length - b.length) > max) return Infinity;
    let before = [], last = Array.from({ length: b.length + 1 }, (_, j) => j);
    for (let i = 1; i <= a.length; i++) {
      const line = [i];
      let least = i;
      for (let j = 1; j <= b.length; j++) {
        let d = Math.min(last[j] + 1, line[j - 1] + 1, last[j - 1] + (a[i - 1] !== b[j - 1]));
        if (i > 1 && j > 1 && a[i - 1] === b[j - 2] && a[i - 2] === b[j - 1]) {
          d = Math.min(d, before[j - 2] + 1);
        }
        line[j] = d;
        if (d < least) least = d;
      }
      if (least > max) return Infinity;
      [before, last] = [last, line];
    }
    return last[b.length] <= max ? last[b.length] : Infinity;
  }
  const maxSlips = key => key.length < 4 ? 0 : key.length < 8 ? 1 : 2;

  /** The department or the region of a term, by its number or its name, maybe
      misspelled; undefined if none. */
  function divisionOf(term) {
    if (depts.has(term.toUpperCase())) return term;
    const keys = [...depts.values(), ...regions.values()].flat().map(d => d.key);
    const far = key => distance(term, key, term.length < 5 ? 0 : maxSlips(term));
    const near = keys.reduce((a, b) => far(b) < far(a) ? b : a);
    return far(near) < Infinity ? near : undefined;
  }

  /** The regions of a department, by its name or number. */
  const around = dept => new Set([...depts]
    .filter(([prefix, names]) => prefix.toLowerCase() === dept || names.some(d => d.key === dept))
    .flatMap(([prefix]) => (regions.get(prefix) || []).map(r => r.key)));

  /** The communes of a misspelled name or department: of the department told by
      the term after it, or of any for a name alone, then for one letter only.
      The department may be the wrong one: those of this very name elsewhere come
      first in the same region, else after one slip. */
  function misspelled(terms, i) {
    const [name, term] = terms.slice(i, i + 2).map(words);
    const dept = term && divisionOf(term);
    const max = term ? maxSlips(name) : Math.min(maxSlips(name), 1);
    if (term ? !dept : !max || i) return [];
    const near = [];
    const region = around(dept);
    for (const [key, gs] of byKey()) {
      const far = distance(name, key, max);
      if (far === Infinity) continue;
      const here = allIn(gs, dept);
      near.push(...here.map(p => ({ p, far })));
      if (!far && !here.length) {
        near.push(...allIn(gs).map(p =>
          ({ p, far: p.regions.some(r => region.has(r.key)) ? 0.5 : 1.5 })));
      }
    }
    return near.sort((a, b) => a.far - b.far || a.p.former - b.p.former)
      .filter((e, _, [first]) => first.far || !e.far).map(e => e.p);
  }

  /**
   * The official names { p, value } for a value, in the format of the base,
   * with the terms before the commune as subplace: "church, St Malo,
   * Ille-et-Vilaine" → "[church] - Saint-Malo (Ille-et-Vilaine)". With slack,
   * misspelled names too.
   */
  function proposed(value, years, slack = false) {
    const terms = termsOf(value);
    const after = terms.map(words);
    for (const from of slack ? [exact, misspelled] : [exact]) {
      for (let i = 0; i < terms.length; i++) {
        const found = from(terms, i);
        if (!found.length) continue;
        const list = from === exact ? uniq(found, years)
          : [...new Set(found.flatMap(p => dated(p, years)))];
        return list.map(p => ({ p, value: (i ? `[${terms.slice(0, i).join(', ')}] - ` : '')
          + valueOf(p, years, after) }));
      }
    }
    return [];
  }

  // ---- the book of places ----

  const SUBPLACE = /^\[([^\]]*)\] *[-–—] *(?=\S)/;
  const placePart = value => value.replace(SUBPLACE, '').trim();

  /** What the table tells of a place with its subplace, null if it is not
      written as in it: a text, or its lines (linesOf). */
  const told = f => value => {
    const p = find(placePart(value));
    return p && f(p);
  };

  /** The official names { value, note, title } proposed for a place with its
      subplace. */
  function near(value) {
    const m = SUBPLACE.exec(value);
    const place = placePart(value);
    if (!groups || !place) return [];
    return proposed(place, null, true).slice(0, MAX_OFFERED).map(e => ({
      value: !m ? e.value : e.value[0] === '[' ? `[${m[1]}, ${e.value.slice(1)}` : m[0] + e.value,
      note: noteOf(e.p), title: detailOf(e.p)
    }));
  }

  /** The two places are written the same or differ by a few letters. */
  function alike(a, b) {
    const [x, y] = [a, b].map(v => words(termsOf(placePart(v)).join(' ')));
    return distance(x, y, maxSlips(x)) < Infinity;
  }

  // ---- the places of the page of a person ----

  /** The years { first, last, label } of a date, as written by the server:
      "1850", "1850-1852", "-1850" before, "1850-" after; null without date or
      before the departments. */
  function spanOf(text) {
    const [from, to = from] = text.split('-');
    const first = from ? +from : -Infinity;
    const last = to ? +to : Infinity;
    return !text || last < 1790 ? null : { first, last, label: text.replace('-', '–') };
  }

  /**
   * The card of a place at a date (spanOf): its lines (linesOf), the names of
   * that time in bold, after the official one when the place has another, or
   * those of its homonyms. Any spelling read by the forms is accepted, but not
   * the slips.
   */
  function card(value, date) {
    if (!groups) return [conf.missing];
    const el = (tag, ...kids) => {
      const e = document.createElement(tag);
      e.append(...kids);
      return e;
    };
    const place = placePart(value);
    const years = spanOf(date);
    const p = find(place);
    const now = p ? dated(p, years) : proposed(place, years).map(e => e.p);
    const terms = termsOf(straight(place));
    const rows = [];
    if (now.length > 1 || now.length && !terms.includes(now[0].name)) {
      rows.push(el('span', conf.official + (years ? ` (${years.label})` : '') + conf.colon + ' '
        + now.slice(0, MAX_OFFERED).map(o => valueOf(o, years)).join(', ')
        + (now.length > MAX_OFFERED ? ' …' : '')));
    }
    const one = p || (now.length === 1 ? now[0] : null);
    if (one) {
      const dept = one.dept || one.rows.at(-1).depts[0];
      const told = terms.map(words).includes(dept?.key) ? dept.name : '';
      rows.push(...linesOf(one, years, told).map(l =>
        el('span', ...l.map((t, i) => l.now?.has(i) ? el('b', t) : t))));
    }
    return rows.length ? rows : [conf.none];
  }

  window.CommunesFr = { load, detail: told(detailOf), lines: told(linesOf), near, alike, card,
    edition: () => edition };

  // ---- suggestions in the place fields ----

  const places = window.AC_ADAPTERS?.datalist_places;
  if (!places) return;

  /** All the places, those of today first, by name. */
  const list = once(() => {
    byKey();
    const all = [...groups.values()].flatMap(placesOf);
    all.forEach(p => { p.folded = write(p.group.fold, p.dept?.fold, p.regions[0]?.fold); });
    return all.sort((a, b) => a.former - b.former || (a.folded < b.folded ? -1 : 1));
  });

  /** The communes of an INSEE code or a postcode, or of its first digits. */
  function byCode(query, years) {
    const q = query.toUpperCase();
    const found = new Map();
    for (const g of groups.values()) {
      for (const r of g.rows) {
        const postcode = r.postcodes.includes(q) && codes(r.postcodes).find(p => p.startsWith(q));
        if (!postcode && !(insee(r) && r.code.startsWith(q))) continue;
        placesOf(g);
        const p = r.places.find(p => isOf(p, years)) || r.places[0];
        if (!found.has(p)) found.set(p, postcode || insee(r));
      }
    }
    const order = ([a], [b]) => isOf(b, years) - isOf(a, years) || a.former - b.former
      || (a.name < b.name ? -1 : 1);
    return [...found].sort(order).slice(0, MAX_SUGGESTED)
      .map(([p, note]) => ({ value: valueOf(p, years), match: query, note }));
  }

  function byText(query, years) {
    const q = fold(query);
    const parts = q.split(' ').filter(Boolean);
    if (!parts.length) return [];
    const slips = proposed(query, years).slice(0, MAX_SUGGESTED)
      .map(e => ({ value: e.value, match: query }));
    const first = new Set(slips.map(e => e.value));
    const starts = [], holds = [];
    const main = list().filter(p => p.main);
    const all = !years ? main : [...list().filter(p => isOf(p, years)),
      ...main.filter(p => !isOf(p, years))];
    for (const p of all) {
      const out = p.folded.startsWith(q) ? starts
        : parts.every(w => p.folded.includes(w)) ? holds : null;
      if (!out || out.length === MAX_SUGGESTED) continue;
      const value = valueOf(p, years);
      if (!first.has(value)) out.push({ value });
    }
    return [...slips, ...starts, ...holds];
  }

  const { below } = places;
  Object.assign(places, {
    suggest: (query, input) => !groups ? []
      : (/^(\d{2,5}|2[ab]\d{0,3})$/i.test(query) ? byCode : byText)(query, yearsOf(input)),
    mark: (value, input) => {
      const p = find(value);
      return !!p && dated(p, yearsOf(input)).includes(p);
    },
    note: value => {
      const p = find(value);
      return p ? noteOf(p) : '';
    },
    detail: value => {
      const p = find(value);
      return p ? detailOf(p) : '';
    },
    // The dropdown does not hide the official names offered
    below: input => {
      const line = document.getElementById(input.id + '_official');
      return line && !line.hidden ? line : below(input);
    }
  });

  // ---- the place fields ----

  /** The place field of a field: itself, or the one of a subplace or a date. */
  function placeField(t) {
    const date = /^(.+)_(yyyy|oryear|prec|cal)$/.exec(t.name || '')?.[1];
    const id = t.dataset?.place
      || (date ? date.startsWith('e_date') ? date.replace('e_date', 'e_place') : date + '_pl' : t.id);
    return id && document.getElementById(id + '_sub')?.dataset.place === id
      ? document.getElementById(id) : null;
  }

  function choose(input, value) {
    places.pick(input, value);
    ['input', 'change'].forEach(t => input.dispatchEvent(new Event(t, { bubbles: true })));
    input.focus();
  }

  /** The line of the official names offered below a place field. */
  function offer(input, near, label) {
    const id = input.id + '_official';
    let line = document.getElementById(id);
    if (!line) {
      if (!near.length) return;
      line = document.createElement('div');
      line.id = id;
      line.className = 'form-text';
      document.getElementById(input.id + '_view').after(line);
    }
    line.hidden = !near.length;
    line.replaceChildren(label, ...near.slice(0, MAX_OFFERED).map(({ p, value }) => {
      const b = document.createElement('button');
      b.type = 'button';
      b.className = 'btn btn-link btn-sm p-0 ms-2 align-baseline';
      b.textContent = value;
      b.title = detailOf(p);
      b.addEventListener('click', () => choose(input, value));
      return b;
    }), near.length > MAX_OFFERED ? ' …' : '');
  }

  function check(input, offering) {
    if (!groups) return;
    const value = places.term(input).trim();
    const years = yearsOf(input);
    const p = find(value);
    const now = p ? dated(p, years) : [];
    const near = p ? now.filter(o => o !== p)
      .map(p => ({ p, value: valueOf(p, years, termsOf(value).map(words)) }))
      : value ? proposed(value, years) : [];
    const official = now.includes(p);
    const label = conf.official + (years ? ` (${years.label})` : '') + conf.colon;
    input.classList.toggle('is-valid', official);
    input.classList.toggle('bg-success-subtle', official);
    input.classList.toggle('bg-warning-subtle', near.length > 0);
    input.title = official ? detailOf(p)
      : near.length ? `${label} ${near.slice(0, MAX_OFFERED).map(e => e.value).join(', ')}` : '';
    if (offering) offer(input, near, label);
  }

  ['input', 'focusin'].forEach(type => document.addEventListener(type, e => {
    const input = placeField(e.target);
    if (input) check(input, true);
  }));

  // The places of the form, once the page is shown, then the suggestions
  const idle = window.requestIdleCallback || setTimeout;
  document.addEventListener('DOMContentLoaded', () => idle(() => load().then(() => {
    if (!groups) return;
    document.querySelectorAll('input[data-place]').forEach(sub => check(placeField(sub), false));
    idle(list);
  })));
})();
