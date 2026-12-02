/* m=PLACES: the list of the places, built from the JSON of the page.
   json=list: the rows of a level, the places found by a search or the
   places of the detailed display, kept once fetched (whole in their default
   order, sorted and paged here; beyond 10000 rows, the page asked, sorted by
   the server). json=sn: the surnames of the places of the rows shown, kept
   too. The links of the toolbar and of the list change the page without
   reloading it; #ps-conf gives the prefix of the links, the limits and the
   words. */
(function () {
  "use strict";
  var conf = document.getElementById("ps-conf");
  var box = document.getElementById("ps-list");
  var form = document.forms.ps;
  if (!conf || !box || !form) return;
  var C = JSON.parse(conf.textContent), T = C.t;
  if (!C.index) return;
  var OPTS = ["f_sort", "up", "a_sort", "word", "start"];
  var EMPTY = { n: 0, i: null, x: [], total: 0, from: 1, full: true, items: [] };
  var lists = new Map(), groups = new Map(), inflight = new Map();
  var opened = new Set(), need = null, where = null, seq = 0;
  var path = C.prefix.slice(0, C.prefix.indexOf("?"));
  var query = C.prefix.slice(C.prefix.indexOf("?") + 1);
  var enc = encodeURIComponent;

  function esc(s) {
    return String(s).replace(/[&<>"']/g, function (c) {
      return "&#" + c.charCodeAt(0) + ";";
    });
  }
  function key(lv) { return lv.join(", "); }
  function label(lv) { return lv.slice().reverse().join(", "); }
  function last(lv) { return lv.length ? lv[lv.length - 1] : ""; }
  function split(s) {
    return s.split(",").map(function (t) { return t.trim(); })
      .filter(function (t) { return t !== ""; });
  }
  function int(s) { return /^[+-]?\d+$/.test(s || "") ? parseInt(s, 10) : null; }
  function bound(n) {
    return n === null ? null : Math.max(1, Math.min(C.rlm_max, n));
  }

  /* the state of the page, from its URL */
  function state() {
    var q = new URLSearchParams(location.search), S = {};
    OPTS.forEach(function (n) { S[n] = q.get(n) === "on"; });
    S.lv = q.has("lv") ? split(q.get("lv")) : null;
    S.k = (q.get("k") || "").trim() !== "" ? q.get("k") : "";
    S.long = q.get("display") === "long";
    S.snl = q.get("snl") === "on";
    S.lx = q.get("lx") === "on";
    S.sb = q.get("sb") || "";
    var r = bound(int(q.get("rlm")));
    S.rlm = r !== null ? r : bound(int(q.get("max_rlm_nbr")));
    if (S.rlm === null) S.rlm = C.rlm;
    S.n = q.get("n");
    S.from = q.get("from");
    return S;
  }

  /* the links */
  function opt(S) {
    return OPTS.filter(function (n) { return S[n]; })
      .map(function (n) { return "&" + n + "=on"; }).join("")
      + (S.rlm !== C.rlm ? "&rlm=" + S.rlm : "");
  }
  function levelUrl(S, lv) {
    return C.prefix + "m=PLACES" + opt(S) + "&lv=" + enc(key(lv));
  }
  function des(lv, exact, sb) {
    return "&lv=" + enc(key(lv))
      + (sb !== undefined ? "&sb=" + enc(sb) : exact ? "&lx=on" : "");
  }
  function icon(href, title, fa) {
    return '<a href="' + href + '" class="ps-act ms-1" title="' + esc(title)
      + '" aria-label="' + esc(title) + '"><i class="fa ' + fa
      + ' fa-sm" aria-hidden="true"></i></a>';
  }
  function book(lv) {
    if (!C.wizard || !lv.length) return "";
    return icon(C.prefix + "m=MOD_DATA&data=place" + (C.inverted ? "" : "&o=r")
      + "&s=" + enc(key(lv)), T.book + " “" + label(lv) + "”",
      "fa-wand-magic-sparkles");
  }
  function suburbBook(lv, one) {
    if (!one || !C.wizard) return book(lv);
    return icon(C.prefix + "m=MOD_DATA&data=place&key=" + one[0] + "&s="
      + enc(one[1]), T.book + " “" + one[1] + "”", "fa-wand-magic-sparkles");
  }

  /* the data, from the cache; [null] when missing, then asked by [need] */
  function list(S, lv, mode, n, from) {
    var p = new URLSearchParams({ lv: key(lv) });
    if (mode === "long") p.set("display", "long");
    if (mode === "k") {
      ["word", "start"].forEach(function (o) { if (S[o]) p.set(o, "on"); });
      p.set("k", S.k);
    }
    var base = p.toString();
    if (lists.has(base)) return lists.get(base);
    ["f_sort", "up", "a_sort"].forEach(function (o) { if (S[o]) p.set(o, "on"); });
    if (n) p.set("n", n);
    if (from) p.set("from", from);
    var full = p.toString();
    if (lists.has(full)) return lists.get(full);
    need.lists.set(full, base);
    return null;
  }
  function gkey(S, ids, graph) {
    return (graph ? "r" + S.rlm : "") + ":" + ids.join(",");
  }
  function group(S, ids, graph) {
    var k = gkey(S, ids, graph);
    if (groups.has(k)) return groups.get(k);
    var tag = graph ? String(S.rlm) : "";
    if (!need.groups.has(tag)) need.groups.set(tag, new Map());
    need.groups.get(tag).set(k, ids.join(","));
    return null;
  }
  function load(k, url, body, store) {
    if (!inflight.has(k)) {
      inflight.set(k, fetch(url, body ? {
        method: "POST",
        headers: { "Content-Type": "application/x-www-form-urlencoded" },
        body: body
      } : undefined)
        .then(function (r) { return r.ok ? r.json() : Promise.reject(r.status); })
        .then(store, function (e) { console.error(e); store(null); })
        .finally(function () { inflight.delete(k); }));
    }
    return inflight.get(k);
  }
  function fetchNeeded(nd) {
    var all = [];
    nd.lists.forEach(function (base, full) {
      all.push(load(full, C.prefix + "m=PLACES&json=list&" + full, null,
        function (d) { lists.set(d && d.full ? base : full, d || EMPTY); }));
    });
    nd.groups.forEach(function (m, tag) {
      var ks = Array.from(m.keys()), g = Array.from(m.values()).join(";");
      all.push(load(tag + ";" + g, path, query + "m=PLACES&json=sn&g=" + enc(g)
        + (tag ? "&r=on&rlm=" + tag : ""), function (l) {
        ks.forEach(function (k, i) {
          groups.set(k, l && l[i] ? l[i] : { s: [], r: "" });
        });
      }));
    });
    return Promise.all(all);
  }
  /* [view ()] once its data is there */
  function build(view) {
    return new Promise(function (resolve) {
      (function pass(tries) {
        need = { lists: new Map(), groups: new Map() };
        var h = view(), nd = need;
        if (!nd.lists.size && !nd.groups.size || tries > 20) resolve(h);
        else fetchNeeded(nd).then(function () { pass(tries + 1); });
      })(0);
    });
  }

  /* sorts and pages */
  function sorted(l, S) {
    if (S.f_sort) {
      return l.slice().sort(function (a, b) {
        return S.up ? a[1] - b[1] : b[1] - a[1];
      });
    }
    return S.a_sort ? l.slice().reverse() : l;
  }
  function size(S, offerAll) {
    var n = int(S.n);
    if (n !== null && n >= 1 && n <= 5000) return n;
    return offerAll && S.n === "all" ? Infinity : C.size;
  }
  function pageOf(d, S) {
    if (!d.full) {
      return { items: d.items, from: d.from, total: d.total,
        upto: d.from + d.items.length - 1 };
    }
    var total = d.total, n = size(S, C.wizard), f = int(S.from);
    var from = n === Infinity || f === null || f < 1 || f > total ? 1 : f;
    var upto = n === Infinity ? total : Math.min(total, from + n - 1);
    return { items: sorted(d.items, S).slice(from - 1, upto), from: from,
      upto: upto, total: total };
  }

  /* the bar of the pages */
  function bar(S, pg) {
    var all = size(S, C.wizard) === Infinity, n = size(S, C.wizard);
    var ns = all ? "all" : String(n);
    var href = (S.k ? C.prefix + "m=PLACES" + opt(S) : levelUrl(S, S.lv || []))
      + (S.long ? "&display=long" : "");
    var tail = S.k ? "&k=" + enc(S.k) : "";
    function url(from) { return href + "&n=" + ns + "&from=" + from + tail; }
    function button(text, h) {
      return '<a class="btn btn-sm btn-outline-primary" href="' + h + '">'
        + esc(text) + "</a>\n";
    }
    var sizes = all ? C.sizes : C.sizes.concat([n]);
    sizes = sizes.filter(function (k, i) { return sizes.indexOf(k) === i; })
      .sort(function (a, b) { return a - b; });
    var h = '<div class="d-flex flex-wrap align-items-center gap-2 my-2">\n'
      + '<select class="form-select form-select-sm w-auto ms-3 ps-size" name="n"'
      + ' aria-label="' + esc(T.rows) + '" title="' + esc(T.rows) + '">\n'
      + sizes.map(function (k) {
        return '<option value="' + k + '"' + (k === n ? " selected" : "") + ">"
          + k + "</option>\n";
      }).join("")
      + (C.wizard ? '<option value="all"' + (all ? " selected" : "") + ">"
        + esc(T.all) + "</option>\n" : "")
      + "</select>\n";
    if (pg.from > 1) h += button(T.previous, url(Math.max(1, pg.from - n)));
    h += '<span class="text-nowrap">'
      + (pg.total === 0 ? "0" : pg.from + "–" + pg.upto + " / " + pg.total)
      + "</span>\n";
    if (pg.upto < pg.total) h += button(T.next, url(pg.upto + 1));
    if (C.wizard && (pg.from > 1 || pg.upto < pg.total)) {
      h += button(T.all, href + "&n=all" + tail);
    }
    return h + "</div>\n";
  }

  /* "(surnames / persons)" of some places, read within the budget of the
     page, else their mentions; with the toggle of their surnames when
     opened, and the link to the graph of their persons */
  function counts(S, ctx, lv, d, n, ids) {
    var mentions = { html: '<span class="text-body-secondary ms-1" title="'
      + esc(T.mentions) + '">(' + n + ")</span>", rlm: "", sn: "" };
    if (!lv.length || n > C.max_list || n > ctx.b || !ids) return mentions;
    ctx.b -= n;
    var g = group(S, ids, true);
    if (!g) return mentions;
    var p = g.s.reduce(function (p, x) { return p + x[1].length; }, 0);
    var persons = p === 1
      ? C.prefix + g.s[0][2] : C.prefix + "m=L&data=place" + d;
    var open = opened.has("s" + d);
    return {
      html: '<span class="text-body-secondary ms-1">(<a class="ps-sn-toggle"'
        + ' data-ps-key="s' + esc(d) + '" data-ps-g="' + gkey(S, ids, true)
        + '" aria-expanded="' + open + '" href="'
        + C.prefix + "m=PLACES" + opt(S) + d + '&snl=on" title="'
        + esc(T.surnames) + '">' + g.s.length + '</a>/<a href="' + persons
        + '" title="' + esc(T.persons) + '">' + p + "</a>)</span>",
      rlm: g.r ? icon(C.prefix + g.r, T.rlm, "fa-bezier-curve") : "",
      sn: open ? '<div class="ps-sn ms-4">' + surnames(S, d, g) + "</div>\n" : ""
    };
  }

  /* the surnames of some places, each with the list of its persons there */
  function surnames(S, d, g) {
    var l = S.f_sort ? g.s.slice().sort(function (a, b) {
      return b[1].length - a[1].length;
    }) : g.s;
    return '<p class="ps-surnames">\n' + l.map(function (x) {
      var persons = x[1].length === 1 ? C.prefix + x[2]
        : C.prefix + "m=L&data=place" + d + "&snf=" + enc(x[0]);
      return '<a href="' + C.prefix + "m=N&v=" + enc(x[0]) + '">' + esc(x[0])
        + '</a>&nbsp;(<a href="' + persons + '">' + x[1].length + "</a>)";
    }).join(", ") + "</p>\n";
  }

  /* a row: a place with places under it unfolds them in place, its
     magnifier enters its level; [text]: the whole place in a search, its
     last term in a level */
  function row(S, ctx, text, r) {
    var lv = r[0], url = levelUrl(S, lv), sub = r[2];
    var open = sub && opened.has("p" + key(lv));
    var c = counts(S, ctx, lv, des(lv), r[1], r[3]);
    return "<li>" + (sub
      ? '<a class="ps-toggle" data-ps-key="p' + esc(key(lv)) + '" href="' + url
        + '" aria-expanded="' + open + '"><i class="fa fa-caret-right fa-fw"'
        + ' aria-hidden="true"></i>' + esc(text(lv)) + "</a>"
      : '<span class="ps-leaf">' + esc(text(lv)) + "</span>")
      + c.html + (sub ? icon(url, T.more, "fa-magnifying-glass") : "")
      + book(lv) + c.rlm + c.sn + (open ? fragment(S, lv) : "") + "</li>\n";
  }

  /* the rows [shown] of the [total] places under a level, after the places
     it names exactly; in a fragment (unfolded in place), a link to the
     level when some are not shown */
  function children(S, ctx, lv, d, shown, total, frag) {
    var h = frag ? '<ul class="list-unstyled ms-4">\n' : '<ul class="list-unstyled">\n';
    d.x.forEach(function (x) {
      var exact = x[0] === "", c = counts(S, ctx, lv,
        exact ? des(lv, true) : des(lv, false, x[0]), x[1], x[2]);
      h += exact
        ? "<li><span class=\"ps-leaf\">" + esc(frag ? last(lv) : label(lv))
          + "</span>" + c.html + book(lv)
        : "<li><span class=\"ps-leaf fst-italic\">" + esc(x[0]) + "</span>"
          + c.html + suburbBook(lv, x[3]);
      h += c.rlm + c.sn + "</li>\n";
    });
    h += shown.map(row.bind(null, S, ctx, last)).join("");
    if (frag && shown.length < total) {
      h += '<li class="ps-leaf"><a href="' + levelUrl(S, lv) + '">… ' + total
        + "</a></li>\n";
    }
    return h + "</ul>\n";
  }
  function fragment(S, lv) {
    var n = size(S, false), d = list(S, lv, "", n, 1);
    if (!d) return "";
    var shown = d.full ? sorted(d.items, S).slice(0, n) : d.items.slice(0, n);
    return children(S, { b: C.budget }, lv, d, shown, d.total, true);
  }

  /* the levels above [lv], each a link, and [lv] */
  function breadcrumb(S, ctx, lv, d) {
    if (!lv.length) return "";
    function crumb(href, text) {
      return '<li class="breadcrumb-item"><a href="' + href + '">' + esc(text)
        + "</a></li>";
    }
    var h = '<nav aria-label="breadcrumb"><ol class="breadcrumb mb-2">'
      + crumb(levelUrl(S, []), T.places);
    lv.slice(0, -1).forEach(function (t, i) {
      h += crumb(levelUrl(S, lv.slice(0, i + 1)), t);
    });
    var c = counts(S, ctx, lv, des(lv), d.n, d.i);
    return h + '<li class="breadcrumb-item active" aria-current="page">'
      + esc(last(lv)) + c.html + book(lv) + c.rlm + "</li></ol></nav>\n";
  }

  /* the detailed display: the places of the page, each with its surnames */
  function details(S, items) {
    var gs = items.map(function (x) { return group(S, [x[3]], false); });
    if (gs.indexOf(null) >= 0) return "";
    return '<ul class="list-unstyled">\n' + items.map(function (x, i) {
      var place = label(x[2]);
      return '<li class="mb-1"><span class="fw-semibold">' + esc(x[0])
        + "</span>" + book(x[2]) + '<br><span class="ms-3">'
        + gs[i].s.map(function (y) {
          var n = y[1].length, h = n === 1 && C.ind
            ? C.prefix + y[2] : C.prefix + "m=N&v=" + enc(y[0]);
          var s = '<a href="' + h + '">' + esc(y[0]) + "</a>&nbsp;(";
          if (n === 1) return s + '<a href="' + C.prefix + y[2] + '">1</a>)';
          if (n >= S.rlm) return s + n + ")";
          return s + '<a href="' + C.prefix + "m=L&data=place&k=" + enc(place)
            + "&nb=" + n + y[1].map(function (ip, j) {
              return "&i" + j + "=" + ip + "&p" + j + "=" + enc(place);
            }).join("") + '">' + n + "</a>)";
        }).join(", ") + "</span></li>\n";
    }).join("") + "</ul>\n";
  }

  /* the list asked by the URL */
  function view(S) {
    if (!S.k && S.lv === null) return "";
    var lv = S.lv || [], ctx = { b: C.budget }, d, pg;
    if (S.k) {
      d = list(S, lv, "k", S.n, S.from);
      if (!d) return "";
      pg = pageOf(d, S);
      return bar(S, pg) + '<ul class="list-unstyled">\n'
        + pg.items.map(row.bind(null, S, ctx, label)).join("") + "</ul>\n";
    }
    if (S.snl && lv.length) {
      d = list(S, lv, "", null, null);
      if (!d) return "";
      var h = breadcrumb(S, { b: 0 }, lv, d), dd, ids = d.i;
      if (S.sb) {
        h += '<p class="fw-semibold">[' + esc(S.sb) + "] - " + esc(label(lv))
          + "</p>\n";
      } else if (S.lx) {
        h += '<p class="fw-semibold"><em>' + esc(label(lv)) + "</em></p>\n";
      }
      if (S.sb || S.lx) {
        var x = d.x.filter(function (x) { return x[0] === (S.sb || ""); })[0];
        ids = x ? x[2] : [];
      }
      dd = S.sb ? des(lv, false, S.sb) : des(lv, S.lx);
      if (d.n > C.budget || !ids) return h;
      var g = group(S, ids, false);
      return g ? h + surnames(S, dd, g) : "";
    }
    if (S.long) {
      d = list(S, lv, "long", S.n, S.from);
      if (!d) return "";
      pg = pageOf(d, S);
      var b = breadcrumb(S, ctx, lv, d) + bar(S, pg), l = details(S, pg.items);
      return l ? b + l : "";
    }
    d = list(S, lv, "", S.n, S.from);
    if (!d) return "";
    pg = pageOf(d, S);
    var crumbs = breadcrumb(S, ctx, lv, d);
    return crumbs + (pg.total ? bar(S, pg) : "")
      + children(S, ctx, lv, d, pg.items, pg.total, false);
  }

  /* the toolbar and the form, as the server writes them for the URL */
  function link(drop, set, keepK) {
    var p = new URLSearchParams(location.search), k = p.get("k");
    drop.concat(["k"]).forEach(function (n) { p.delete(n); });
    set.forEach(function (x) { if (x[1] !== null) p.append(x[0], x[1]); });
    if (keepK && k) p.append("k", k);
    return location.pathname + "?" + p.toString();
  }
  function press(a, on, ic, title) {
    a.classList.toggle("btn-secondary", on);
    a.classList.toggle("btn-outline-secondary", !on);
    if (a.hasAttribute("aria-pressed")) a.setAttribute("aria-pressed", String(on));
    if (ic) a.querySelector("i").className = "fas fa-arrow-down-" + ic;
    if (title) a.title = a.dataset.title + " (" + title + ")";
  }
  function hidden(name, value) {
    var i = form.querySelector('input[type="hidden"][name="' + name + '"]');
    if (value === null) { if (i) i.remove(); return; }
    if (!i) {
      i = document.createElement("input");
      i.type = "hidden";
      i.name = name;
      form.insertBefore(i, form.firstChild);
    }
    i.value = value;
  }
  function toolbar(S) {
    var q = new URLSearchParams(location.search);
    var f = q.get("f_sort") === "on", a = q.get("a_sort") === "on";
    var up = q.get("up") === "on", lng = q.get("display") === "long";
    var el = function (n) { return form.querySelector('[data-ps="' + n + '"]'); };
    el("all").href = link(["lv", "from"], [["lv", ""]], false);
    var alpha = el("alpha"), freq = el("freq"), long = el("long");
    alpha.href = link(["a_sort", "f_sort", "up", "from"],
      [["a_sort", !f && !a ? "on" : null]], true);
    press(alpha, !f, !f && a ? "z-a" : "a-z", !f && a ? "Z → A" : "A → Z");
    freq.href = link(["f_sort", "up", "a_sort", "from"],
      [["f_sort", "on"], ["up", f && !up ? "on" : null]], true);
    press(freq, f, f && up ? "1-9" : "9-1", f && up ? "1 → 9" : "9 → 1");
    long.href = link(["display", "from"], [["display", lng ? null : "long"]], true);
    long.hidden = (q.get("k") || "") !== "";
    press(long, lng);
    form.elements.k.value = q.get("k") || "";
    ["word", "start"].forEach(function (n) { form.elements[n].checked = S[n]; });
    var r = form.elements.rlm;
    r.value = q.get("rlm") || q.get("max_rlm_nbr") || r.dataset.default;
    hidden("lv", S.lv && S.lv.length ? key(S.lv) : null);
    hidden("display", lng ? "long" : null);
  }

  function draw() {
    var S = state(), my = ++seq;
    var here = (S.lv ? key(S.lv) : "\n") + "\n" + S.k;
    if (here !== where) { opened.clear(); where = here; }
    toolbar(S);
    return build(function () { return view(S); }).then(function (h) {
      if (my === seq) box.innerHTML = h;
    });
  }
  function go(url) {
    history.pushState(null, "", url);
    draw();
    window.scrollTo(0, 0);
  }

  /* a toggle: its surnames or its places; unfolded again, they go */
  function toggle(a) {
    var k = a.dataset.psKey, li = a.closest("li"), sn = k.charAt(0) === "s";
    var block = li.querySelector(sn ? ":scope > .ps-sn" : ":scope > ul");
    if (opened.has(k)) {
      opened.delete(k);
      if (block) block.remove();
      a.setAttribute("aria-expanded", "false");
      return;
    }
    var S = state(), g = groups.get(a.dataset.psG);
    if (sn && !g) return;
    opened.add(k);
    build(function () {
      if (!sn) return fragment(S, split(k.slice(1)));
      return '<div class="ps-sn ms-4">' + surnames(S, k.slice(1), g) + "</div>\n";
    }).then(function (h) {
      if (!opened.has(k) || !li.isConnected) return;
      var sub = sn && li.querySelector(":scope > ul");
      if (sub) sub.insertAdjacentHTML("beforebegin", h);
      else li.insertAdjacentHTML("beforeend", h);
      a.setAttribute("aria-expanded", "true");
    });
  }

  document.addEventListener("click", function (ev) {
    if (ev.defaultPrevented || ev.button !== 0 || ev.ctrlKey || ev.metaKey
      || ev.shiftKey || ev.altKey) return;
    var a = ev.target.closest("a[href]");
    if (!a || !(box.contains(a) || form.contains(a))) return;
    if (a.dataset.psKey && !a.closest(".breadcrumb")) {
      ev.preventDefault();
      toggle(a);
      return;
    }
    var u = new URL(a.href, location.href);
    if (u.origin !== location.origin || u.pathname !== location.pathname
      || u.searchParams.get("m") !== "PLACES") return;
    ev.preventDefault();
    go(u.href);
  });
  box.addEventListener("change", function (ev) {
    if (!ev.target.matches("select.ps-size")) return;
    var p = new URLSearchParams(location.search), k = p.get("k");
    ["from", "n", "k"].forEach(function (n) { p.delete(n); });
    p.set("n", ev.target.value);
    if (k !== null) p.append("k", k);
    go(location.pathname + "?" + p.toString());
  });
  /* the form: rlm left out at its default, k last in the URL */
  form.addEventListener("submit", function (ev) {
    ev.preventDefault();
    var q = new URLSearchParams(new FormData(form)), k = q.get("k");
    var r = form.elements.rlm;
    if (r.value === r.dataset.default) q.delete("rlm");
    q.delete("k");
    if (k !== null) q.append("k", k);
    go(form.action + "?" + q.toString());
  });
  window.addEventListener("popstate", draw);
  draw();
})();
