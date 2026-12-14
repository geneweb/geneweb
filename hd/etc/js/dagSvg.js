/**
 * dagSvg.js — GeneWeb DAG table: overlay clean SVG connectors.
 * Pipes/hr from the HTML are hidden; lines are drawn as SVG. A vertical
 * connector stops at a real portrait but crosses an empty (reserved) image
 * slot to reach the text.
 */
(function () {
  'use strict';

  document.addEventListener('DOMContentLoaded', init);

  function init() {
    const table = document.getElementById('dag');
    if (!table) return;

    table.querySelectorAll('td.dag-collapse').forEach(function (td) {
      td.style.visibility = 'hidden';
      td.style.padding = '0';
    });
    table.querySelectorAll('td.dag-bar').forEach(function (td) {
      td.style.visibility = 'hidden';
    });
    table.querySelectorAll('td hr').forEach(function (hr) {
      hr.style.visibility = 'hidden';
    });

    const parent = table.parentElement;
    if (window.getComputedStyle(parent).position === 'static') {
      parent.style.position = 'relative';
    }
    const svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
    svg.id = 'dag-svg-overlay';
    svg.style.cssText =
      'position:absolute;top:0;left:0;width:100%;height:100%;' +
      'overflow:visible;pointer-events:none;z-index:5';
    parent.appendChild(svg);

    requestAnimationFrame(function () { drawConnectors(table, svg); });
  }

  function classifyRow(tr) {
    let hasBar = false, hasBranch = false, hasContent = false, hasHr = false;
    for (const td of tr.cells) {
      if (td.classList.contains('dag-bar')) { hasBar = true; continue; }
      const hr = td.querySelector('hr');
      if (hr) {
        hasHr = true;
        if (hr.className === 'right' || hr.className === 'left') hasBranch = true;
        continue;
      }
      if (td.querySelector('a[id]')) hasContent = true;
    }
    if (hasContent) return 'content';
    if (hasBar) return 'bar';
    if (hasBranch) return 'branch';
    if (hasHr) return 'sibling';
    return 'empty';
  }

  function buildColStarts(tr) {
    const map = new Map();
    let col = 0;
    for (const td of tr.cells) {
      map.set(td, col);
      col += parseInt(td.getAttribute('colspan') || '1', 10);
    }
    return map;
  }

function buildContentIndex(rows, rowType, colStarts, toSVG) {
    const idx = {};
    rows.forEach(function (tr, ri) {
      if (rowType[ri] !== 'content') return;
      const colMap = colStarts[ri];
      idx[ri] = [];
      for (const td of tr.cells) {
        if (!td.querySelector('a[id]')) continue;
        const tdR = toSVG(td.getBoundingClientRect());

        // Connector stops at the outermost visible content — text or a real
        // portrait, wherever the image sits in the cell — but crosses an
        // empty reserved slot (no <img>) to reach the text.
        let top = null, bottom = null;
        td.querySelectorAll('span.text-nowrap, img, bdo').forEach(function (el) {
          const r = toSVG(el.getBoundingClientRect());
          if (r.h < 1) return;
          if (top === null || r.y < top) top = r.y;
          if (bottom === null || r.y + r.h > bottom) bottom = r.y + r.h;
        });

        const cs = colMap.get(td);
        const ce = cs + parseInt(td.getAttribute('colspan') || '1', 10);
        idx[ri].push({
          cs, ce, cx: tdR.cx, adopted: td.hasAttribute('data-adopted'),
          contentTop: top !== null ? top : tdR.y,
          contentBottom: bottom !== null ? bottom : tdR.y + tdR.h,
        });
      }
    });
    return idx;
  }

  function findOverlap(idx, ri, cs, ce) {
    const entries = idx[ri];
    if (!entries) return null;
    for (const e of entries) {
      if (e.cs < ce && e.ce > cs) return e;
    }
    return null;
  }

  function buildBranchIndex(rows, rowType, toSVG) {
    const idx = {};
    rows.forEach(function (tr, ri) {
      if (rowType[ri] !== 'branch' && rowType[ri] !== 'sibling') return;
      let rowY = null;
      for (const td of tr.cells) {
        const hr = td.querySelector('hr');
        if (!hr) continue;
        rowY = toSVG(td.getBoundingClientRect()).cy;
        break;
      }
      idx[ri] = { y: rowY };
    });
    return idx;
  }

  function drawConnectors(table, svg) {
    const pRect = svg.parentElement.getBoundingClientRect();
    function toSVG(r) {
      return {
        x: r.left - pRect.left, y: r.top - pRect.top,
        w: r.width, h: r.height,
        cx: r.left - pRect.left + r.width / 2,
        cy: r.top - pRect.top + r.height / 2,
      };
    }

    const rows = Array.from(table.rows);
    const nRows = rows.length;
    const rowType = rows.map(classifyRow);
    const colStarts = rows.map(buildColStarts);
    const contentIdx = buildContentIndex(rows, rowType, colStarts, toSVG);
    const branchIdx = buildBranchIndex(rows, rowType, toSVG);

    const STROKE = 'var(--color-border-secondary, #999)';

    function nearestSig(ri, dir) {
      for (let r = ri + dir; r >= 0 && r < nRows; r += dir) {
        const t = rowType[r];
        if (t === 'content' || t === 'branch' || t === 'sibling') {
          return { ri: r, type: t };
        }
      }
      return null;
    }

    /* Vertical bars */
    rows.forEach(function (tr, ri) {
      if (rowType[ri] !== 'bar') return;
      const colMap = colStarts[ri];

      for (const td of tr.cells) {
        if (!td.classList.contains('dag-bar')) continue;
        const barR = toSVG(td.getBoundingClientRect());
        if (barR.w < 1) continue;

        const cs = colMap.get(td);
        const ce = cs + parseInt(td.getAttribute('colspan') || '1', 10);

        const sigAbove = nearestSig(ri, -1);
        const sigBelow = nearestSig(ri, +1);

        const aboveIsBranch = sigAbove &&
          (sigAbove.type === 'branch' || sigAbove.type === 'sibling');
        const belowIsBranch = sigBelow &&
          (sigBelow.type === 'branch' || sigBelow.type === 'sibling');

        let y1 = barR.y;
        if (aboveIsBranch) {
          const b = branchIdx[sigAbove.ri];
          if (b && b.y !== null) y1 = b.y;
        } else if (sigAbove && sigAbove.type === 'content') {
          const e = findOverlap(contentIdx, sigAbove.ri, cs, ce);
          if (e) y1 = e.contentBottom;
        }

        let y2 = barR.y + barR.h;
        let toAdopted = false;
        if (belowIsBranch) {
          const b = branchIdx[sigBelow.ri];
          if (b && b.y !== null) y2 = b.y;
        } else if (sigBelow && sigBelow.type === 'content') {
          const e = findOverlap(contentIdx, sigBelow.ri, cs, ce);
          if (e) { y2 = e.contentTop; toAdopted = e.adopted; }
        }

        let cx = barR.cx;
        if (aboveIsBranch) {
          if (sigBelow && sigBelow.type === 'content') {
            const e = findOverlap(contentIdx, sigBelow.ri, cs, ce);
            if (e) cx = e.cx;
          }
        } else if (sigAbove && sigAbove.type === 'content') {
          const e = findOverlap(contentIdx, sigAbove.ri, cs, ce);
          if (e) cx = e.cx;
        }

        if (y2 > y1 + 1) {
          const link = td.querySelector('a');
          makeBar(svg, cx, y1, y2, STROKE,
            link ? link.getAttribute('href') : null,
            link ? link.getAttribute('title') : null,
            td.classList.contains('dag-dashed') || toAdopted);
        }
      }
    });

    /* Bars in a row of persons: the place of the spouse of a union of
       children adopted by a person alone */
    rows.forEach(function (tr, ri) {
      if (rowType[ri] !== 'content') return;
      const colMap = colStarts[ri];
      for (const td of tr.cells) {
        if (!td.classList.contains('dag-bar')) continue;
        const r = toSVG(td.getBoundingClientRect());
        if (r.w < 1) continue;
        const cs = colMap.get(td);
        const ce = cs + parseInt(td.getAttribute('colspan') || '1', 10);
        const above = nearestSig(ri, -1);
        const e = above && above.type === 'content'
          ? findOverlap(contentIdx, above.ri, cs, ce) : null;
        makeBar(svg, r.cx, e ? e.contentBottom : r.y, r.y + r.h, STROKE,
          null, null, td.classList.contains('dag-dashed'));
      }
    });

    /* Horizontal connectors */
    rows.forEach(function (tr, ri) {
      if (rowType[ri] !== 'branch' && rowType[ri] !== 'sibling') return;

      const colMap = colStarts[ri];
      const bInfo = branchIdx[ri];
      const midY = bInfo && bInfo.y !== null ? bInfo.y : null;

      const hrCells = [];
      for (const td of tr.cells) {
        const hr = td.querySelector('hr');
        if (!hr) continue;
        const cs = colMap.get(td);
        const ce = cs + parseInt(td.getAttribute('colspan') || '1', 10);
        hrCells.push({ td, cls: hr.className, cs, ce });
      }
      hrCells.sort(function (a, b) { return a.cs - b.cs; });

      const runs = [];
      let cur = [];
      hrCells.forEach(function (c, i) {
        if (i > 0 && c.cs !== hrCells[i - 1].ce) { runs.push(cur); cur = []; }
        cur.push(c);
      });
      if (cur.length) runs.push(cur);

      runs.forEach(function (run) {
        const dashed = !run.some(function (c) {
          return c.cls === 'right' || c.cls === 'left';
        });
        run.forEach(function (c) {
          const r = toSVG(c.td.getBoundingClientRect());
          if (r.w < 1) return;
          const y = midY !== null ? midY : r.cy;
          const adopted = c.td.classList.contains('dag-dashed');
          if (c.cls === 'full') {
            svg.appendChild(makeLine(r.x, y, r.x + r.w, y, STROKE, '1', dashed || adopted));
          } else if (c.cls === 'right') {
            svg.appendChild(makeLine(r.cx, y, r.x + r.w, y, STROKE, '1', adopted));
          } else if (c.cls === 'left') {
            svg.appendChild(makeLine(r.x, y, r.cx, y, STROKE, '1', adopted));
          }
        });
      });
    });

    drawInlineBars(table, svg, rows, rowType, branchIdx, toSVG, STROKE);
    drawSpouseLinks(table, svg, toSVG, STROKE);
  }

  /* Compact tree (t=TV): the bars are characters inside the cells of the
     persons (span.dag-vbar, up above a person, down under a spouse) and the
     place of a missing spouse is a cell with a dashed background
     (td.dag-sole). Draw them up to the bracket of the next row, or to the
     middle of an empty row between, where the bar of the other side ends. */
  function drawInlineBars(table, svg, rows, rowType, branchIdx, toSVG, stroke) {
    function edge(ri) {
      const tr = rows[ri];
      if (!tr) return null;
      if (rowType[ri] === 'branch' || rowType[ri] === 'sibling') {
        const b = branchIdx[ri];
        return b && b.y !== null ? b.y : null;
      }
      if (rowType[ri] === 'empty') {
        const r = toSVG(tr.getBoundingClientRect());
        return r.y + r.h / 2;
      }
      return null;
    }
    table.querySelectorAll('span.dag-vbar').forEach(function (span) {
      const td = span.closest('td');
      const ri = rows.indexOf(td.parentElement);
      const s = toSVG(span.getBoundingClientRect());
      const t = toSVG(td.getBoundingClientRect());
      if (s.w < 1) return;
      const up = span.getAttribute('data-dir') === 'up';
      const e = edge(up ? ri - 1 : ri + 1);
      const y1 = up ? (e !== null ? e : t.y) : s.y;
      const y2 = up ? s.y + s.h : (e !== null ? e : t.y + t.h);
      const link = span.querySelector('a');
      span.style.visibility = 'hidden';
      makeBar(svg, s.cx, y1, y2, stroke,
        link ? link.getAttribute('href') : null,
        link ? link.getAttribute('title') : null,
        span.classList.contains('dag-dashed'));
    });
    table.querySelectorAll('td.dag-sole').forEach(function (td) {
      const ri = rows.indexOf(td.parentElement);
      const t = toSVG(td.getBoundingClientRect());
      const first = td.querySelector('span');
      const f = first ? toSVG(first.getBoundingClientRect()) : null;
      const y1 = f ? f.y + f.h : t.y;
      const e = edge(ri + 1);
      td.style.background = 'none';
      makeBar(svg, t.cx, y1, e !== null ? e : t.y + t.h, stroke,
        null, null, true);
    });
  }

  /* One person married to several people of the graph is shown inline
     beside each partner (e.g. Louis XIV beside Maria-Teresa and beside
     Françoise d'Aubigné). Join the cells carrying the same spouse,
     identified by data-sp, with a dashed arc under the spouse lines. */
  function drawSpouseLinks(table, svg, toSVG, stroke) {
    const groups = new Map();
    table.querySelectorAll('span[data-sp]').forEach(function (span) {
      const td = span.closest('td');
      const key = span.getAttribute('data-sp');
      if (!groups.has(key)) groups.set(key, []);
      const list = groups.get(key);
      if (list.some(function (e) { return e.td === td; })) return;
      const anchor = span.querySelector('a') || span;
      const r = toSVG(anchor.getBoundingClientRect());
      if (r.w < 1) return;
      list.push({ td, x: r.cx, y: r.y + r.h + 2 });
    });

    const tableBottom = toSVG(table.getBoundingClientRect());
    let lowest = tableBottom.y + tableBottom.h;
    groups.forEach(function (list) {
      if (list.length < 2) return;
      list.sort(function (a, b) { return a.x - b.x; });
      for (let i = 1; i < list.length; i++) {
        const a = list[i - 1], b = list[i];
        const dip = Math.min(40, Math.max(14, Math.abs(b.x - a.x) / 8));
        const cy = Math.max(a.y, b.y) + dip;
        const path = document.createElementNS('http://www.w3.org/2000/svg', 'path');
        path.setAttribute('d',
          'M' + a.x + ',' + a.y +
          ' C' + a.x + ',' + cy + ' ' + b.x + ',' + cy + ' ' + b.x + ',' + b.y);
        path.setAttribute('fill', 'none');
        path.setAttribute('stroke', stroke);
        path.setAttribute('stroke-width', '1');
        path.setAttribute('stroke-dasharray', '4 3');
        svg.appendChild(path);
        lowest = Math.max(lowest, (a.y + b.y) / 4 + cy * 3 / 4);
      }
    });
    /* An arc under the last row must not run into what follows the table. */
    const overflow = lowest - (tableBottom.y + tableBottom.h);
    if (overflow > 0) table.style.marginBottom = Math.ceil(overflow + 4) + 'px';
  }

function makeBar(svg, cx, y1, y2, stroke, href, title, dashed) {
    const visible = makeLine(cx, y1, cx, y2, stroke, '1', dashed);
    if (!href) { svg.appendChild(visible); return; }
    const SVG = 'http://www.w3.org/2000/svg';
    const a = document.createElementNS(SVG, 'a');
    a.classList.add('dag-link');
    a.setAttribute('href', href);
    a.setAttributeNS('http://www.w3.org/1999/xlink', 'href', href);
    if (title) {
      const t = document.createElementNS(SVG, 'title');
      t.textContent = title;
      a.appendChild(t);
    }
    const hit = makeLine(cx, y1, cx, y2, 'transparent', '12', false);
    hit.style.pointerEvents = 'stroke';
    hit.style.cursor = 'pointer';
    a.appendChild(hit);
    a.appendChild(visible);
    svg.appendChild(a);
  }

  function makeLine(x1, y1, x2, y2, stroke, sw, dashed) {
    const l = document.createElementNS('http://www.w3.org/2000/svg', 'line');
    l.setAttribute('x1', x1); l.setAttribute('y1', y1);
    l.setAttribute('x2', x2); l.setAttribute('y2', y2);
    l.setAttribute('stroke', stroke);
    l.setAttribute('stroke-width', sw);
    l.setAttribute('stroke-linecap', 'round');
    if (dashed) {
      /* Phase bound to the page, so that overlapping dashed lines match */
      l.setAttribute('stroke-dasharray', '4 3');
      l.setAttribute('stroke-dashoffset', String((x1 + y1) % 7));
    }
    return l;
  }

})();