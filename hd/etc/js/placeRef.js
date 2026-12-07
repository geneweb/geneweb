// The reference sources of places, first names, surnames, occupations and
// titles: the geocoding of the Géoplateforme (communes, hamlets and named
// places), the Dictionnaire topographique de la France (DicoTopo) and
// Wikidata, asked by the browser. Used by the editor of the books
// (m=MOD_DATA, upddata.js) and the previews of the place corrections
// (m=PLACE_TERMS, placeFix.js).
// eslint-disable-next-line no-unused-vars
const PlaceRef = (() => {
  'use strict';
  const GEO = 'https://data.geopf.fr/geocodage/search';
  const DICOTOPO = 'https://dicotopo.cths.fr';
  const WIKIDATA = 'https://www.wikidata.org/w/api.php';
  const GIVEN = 'P31=Q202444|P31=Q12308941|P31=Q11879590|P31=Q3409032|P31=Q3409027';
  // the classes of the Wikidata items of a book (haswbstatement filter)
  const CLASSES = {
    fn: GIVEN, fna: GIVEN, sn: 'P31=Q101352', sna: 'P31=Q101352',
    occu: 'P31=Q28640|P31=Q12737077', title: 'P31=Q355567'
  };
  const getJSON = (url, params) =>
    fetch(`${url}?${new URLSearchParams(params)}`, { referrerPolicy: 'no-referrer' })
      .then(r => r.ok ? r.json() : Promise.reject(r.status));
  const fold = s => s.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase()
    .replace(/[^\p{L}\p{N}]+/gu, ' ').trim();
  const paren = t => {
    const m = /^(.+?)\s*\(([^()]+)\)$/.exec(t);
    return m ? [m[1], m[2]] : [t];
  };
  // a place: its suburb, its town (the first term, the last one when the
  // places of the base are inverted) and all its terms
  const placeParts = (value, inverted) => {
    const m = /^\[([^\]]*)\]\s*[-\u2013\u2014]\s*/.exec(value);
    const terms = (m ? value.slice(m[0].length) : value).split(',')
      .map(t => t.trim()).filter(Boolean);
    return {
      suburb: m ? m[1].trim() : '',
      town: paren((inverted ? terms.at(-1) : terms[0]) ?? '')[0],
      terms: terms.flatMap(paren)
    };
  };
  const text = html => html
    ? new DOMParser().parseFromString(html, 'text/html').body.textContent.trim() : '';
  // "Crotoy (Le)" written "Le Crotoy"
  const article = s => s.replace(/^(.+) \((L[’']|Le|La|Les)\)$/,
    (_, n, a) => /[’']$/.test(a) ? a + n : `${a} ${n}`);
  // the places and old forms of the Dictionnaire topographique de la France
  // named as [q], exact words first, of the department [dep] if known
  const dicotopo = (q, dep) => {
    const words = fold(q).split(' ').filter(Boolean);
    if (!words.length) return Promise.resolve([]);
    const query = words
      .map(w => `label.folded:${w.length > 3 ? `(${w}^2 OR ${w}~1)` : w}`)
      .concat(dep ? [`dep-id:${dep}`] : []).join(' ');
    const seen = new Set();
    return getJSON(`${DICOTOPO}/api/1.0/search`, { query, 'page[size]': 12 })
      .then(r => r.data
        .filter(({ attributes: a }) => !seen.has(a['place-id']) && seen.add(a['place-id']))
        .map(({ type, attributes: a }) => ({
          name: article(a['place-label']),
          picks: [a['commune-label'], a.region], details: [a.dpt],
          note: text((a.descriptions ?? a['place-desc'] ?? [])[0]),
          forms: type === 'place-old-label'
            ? [text(a['rich-date'] ? `${a['rich-label']} (${a['rich-date']})` : a['rich-label'])]
            : (a['old-labels'] ?? []).map(text),
          link: { href: `${DICOTOPO}/places/${a['place-id']}`, title: 'DicoTopo', icon: 'fa fa-book' }
        })));
  };
  const geo = (q, type) => q.length < 3 ? Promise.resolve([])
    : getJSON(GEO, { q, type, limit: 6 }).then(r => r.features.map(f => f.properties));
  // one request at a time, retried once a second later when refused for
  // too many requests (HTTP 429)
  let queue = Promise.resolve();
  const wdJSON = params => {
    const run = () => getJSON(WIKIDATA, params);
    queue = queue.catch(() => {}).then(run).catch(e => e === 429
      ? new Promise(ok => setTimeout(ok, 1000)).then(run) : Promise.reject(e));
    return queue;
  };
  // the languages whose labels and aliases are offered as other names: the
  // regional and neighbouring languages of French places (German names of
  // Alsace-Moselle, Breton, Occitan...)
  const NAME_LANGS = ['mul', 'fr', 'de', 'br', 'oc', 'co', 'eu', 'ca', 'it', 'nl', 'lb'];
  const wikidata = (q, cls, lang) => {
    if (!q) return Promise.resolve([]);
    const ids = cls
      ? wdJSON({
          action: 'query', list: 'search', srsearch: `${q} haswbstatement:${cls}`,
          srnamespace: 0, srlimit: 8, format: 'json', origin: '*'
        }).then(r => r.query.search.map(e => e.title))
      : wdJSON({
          action: 'wbsearchentities', search: q, language: lang, uselang: lang,
          type: 'item', limit: 8, format: 'json', origin: '*'
        }).then(r => r.search.map(e => e.id));
    return ids.then(ids => ids.length ? wdJSON({
      action: 'wbgetentities', ids: ids.join('|'), props: 'labels|descriptions|aliases',
      languages: [...new Set([lang, ...NAME_LANGS])].join('|'), languagefallback: 1,
      format: 'json', origin: '*'
    }).then(r => ids.map(id => {
      const e = r.entities[id] ?? {};
      const name = e.labels?.[lang]?.value;
      const other = [...Object.values(e.labels ?? {}),
        ...Object.values(e.aliases ?? {}).flat()].map(v => v.value);
      return {
        name, details: [e.descriptions?.[lang]?.value],
        forms: [...new Set(other)].filter(s => s !== name),
        link: { href: `https://www.wikidata.org/wiki/${id}`, title: 'Wikidata', icon: 'fab fa-wikipedia-w' }
      };
    }).filter(e => e.name)) : []);
  };

  // the sources to ask about [value], an entry of the book [data] ("place",
  // "domain", "fn", "sn", "occu"...): the terms of the entry, and the
  // groups of answers [{ head, items: Promise }]; [labels]: the heads of
  // the communes and of the named places ([cities], [places])
  const sources = (value, { data, inverted = false, lang = 'en', labels = {} }) => {
    const { cities, places } = labels;
    let terms = [value];
    let parts;
    if (data === 'place' || data === 'domain') {
      const p = placeParts(value, inverted);
      const context = e => (e.context ?? '').split(', ').slice(1);
      terms = [p.suburb, ...p.terms].filter(Boolean);
      const folded = new Set(terms.map(fold));
      const communes = geo(p.town, 'municipality');
      // the department of the town: the one named in the entry, else the
      // one of the only municipality of this name
      const topo = communes.catch(() => []).then(c => {
        const same = c.filter(e => fold(e.name) === fold(p.town));
        const dep = c.find(e => folded.has(fold(context(e)[0] ?? '')))
          ?? (same.length === 1 ? same[0] : null);
        return dicotopo(p.suburb || p.town, dep?.depcode);
      });
      parts = [
        { head: 'DicoTopo', items: topo },
        { head: cities, items: communes.then(c => c.map(e => ({
          name: e.name, picks: context(e),
          details: [e.postcode, `Insee ${e.citycode}`]
        }))) },
        { head: places, items: geo(p.suburb ? `${p.suburb} ${p.town}` : p.town, 'locality')
          .then(l => l.map(e => ({
            name: e.name, picks: [e.city, ...context(e)], details: [e.postcode]
          }))) },
        { head: 'Wikidata', items: wikidata(p.town, null, lang) }
      ];
    } else {
      // each first name, each occupation without its dates, apart
      const words = data === 'fn' || data === 'fna' ? value.split(/\s+/)
        : data === 'occu' ? value.replace(/\s*\([^()]*\d[^()]*\)/g, '').split(',')
        : [value];
      terms = [...new Set(words.map(t => t.trim()).filter(Boolean))];
      parts = terms.map(t => ({ head: `Wikidata · ${t}`, items: wikidata(t, CLASSES[data], lang) }));
    }
    return { terms, parts };
  };

  // [render(groups, pending)] called as each source answers, in the order
  // of [parts], then once all have; rejected when all of them fail
  const collect = (parts, render) => {
    const done = parts.map(() => null);
    const show = () => render(done.filter(Boolean), done.includes(null));
    return Promise.allSettled(parts.map((g, i) => g.items.then(
      items => { done[i] = { head: g.head, items }; show(); },
      err => { done[i] = { head: g.head, items: [] }; throw err; })))
      .then(r => {
        if (r.every(e => e.status === 'rejected')) throw r[0].reason;
        show();
      });
  };

  // the answers as nodes, the terms of the entry in bold (waved when written
  // otherwise); a choice carries its text in [data-v]; [labels]: the titles
  // [same], [near] and [use]
  const nodes = (groups, terms, labels) => {
    const { same, near, use } = labels;
    const fold1 = c => {
      const f = c.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase();
      return f.length !== 1 ? c : /[\p{L}\p{N}]/u.test(f) ? f : ' ';
    };
    // folded code unit by code unit, so that offsets are those of [s]
    const fold0 = s => Array.prototype.map.call(s, fold1).join('');
    const keys = terms.filter(t => t.length > 2).map(t => [t, fold0(t)])
      .filter(([, k]) => k.trim());
    const el = (tag, cls = '', ...kids) => {
      const e = document.createElement(tag);
      e.className = cls;
      e.append(...kids);
      return e;
    };
    // [s] with the terms of the entry in bold, waved when written otherwise
    const hl = s => {
      const f = fold0(s);
      const hits = [];
      for (const [t, k] of keys) {
        for (let i = f.indexOf(k); i >= 0; i = f.indexOf(k, i + k.length)) {
          hits.push([i, i + k.length, s.slice(i, i + k.length) === t]);
        }
      }
      hits.sort((x, y) => x[0] - y[0] || y[1] - x[1]);
      const out = [];
      let at = 0;
      for (const [i, j, exact] of hits) {
        if (i < at) continue;
        const b = el('b', exact ? '' : 'book-near', s.slice(i, j));
        b.title = exact ? same : near;
        out.push(s.slice(at, i), b);
        at = j;
      }
      out.push(s.slice(at));
      return out;
    };
    const pick = (tag, cls, s, v = s) => {
      const e = el(tag, cls, ...hl(s));
      e.dataset.v = v;
      e.title = use;
      if (tag === 'button') e.type = 'button';
      return e;
    };
    const nodes = groups.filter(g => g.items.length).flatMap(g => {
      const ul = el('ul', 'list-unstyled mb-0');
      for (const c of g.items) {
        const li = el('li', '',
          pick('button', 'btn btn-link btn-sm p-0 align-baseline', c.name),
          ...(c.picks ?? []).filter(Boolean).flatMap(s => [' · ', pick('span', 'book-pick', s)]),
          ...c.details.filter(Boolean).flatMap(s => [' · ', ...hl(s)]));
        if (c.link) {
          const w = el('a', 'ms-2', el('i', c.link.icon));
          w.href = c.link.href;
          w.target = '_blank';
          w.rel = 'noreferrer noopener';
          w.title = c.link.title;
          li.append(w);
        }
        if (c.note) li.append(el('div', 'text-body-secondary', ...hl(c.note)));
        if (c.forms?.length) {
          li.append(el('div', 'fst-italic', ...c.forms.flatMap((s, i) =>
            [i ? ', ' : '', pick('span', 'book-pick', s, paren(s)[0])])));
        }
        ul.append(li);
      }
      return [el('div', 'fw-semibold mt-1', g.head), ul];
    });
    return nodes;
  };

  return { sources, collect, nodes, paren };
})();
