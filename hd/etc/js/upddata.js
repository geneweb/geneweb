/* global PlaceRef, CommunesFr */
(() => {
  const { notify, toast } = InplaceEdit;
  // At once: the smooth scrolling of Bootstrap is stopped where it is by
  // autosize, which puts the page back at each update of the field
  const NEAREST = { block: 'nearest', behavior: 'instant' };
  // The characters grouped with others that have no accent to remove
  const LETTERS = { œ: 'oe', æ: 'ae', ß: 'ss', ø: 'o', ł: 'l', đ: 'd', '’': "'" };
  const BookEdit = {
    a: null,
    column: null,
    shifts: new Map(),
    init() {
      this.list = document.getElementById('main-content');
      const filter = document.getElementById('book-filter');
      this.prefix = filter?.value;
      filter?.addEventListener('input', () => this.filter(filter.value));
      if (window.CommunesFr && this.entries().length) {
        CommunesFr.load().then(() => {
          this.entries().forEach(a => this.mark(a));
          if (this.a && this.official) {
            this.propose();
            this.fit();
          }
          const cog = document.getElementById('book-help')?.nextElementSibling
            .content.querySelector('.book-cog');
          if (cog) cog.textContent = CommunesFr.edition();
        });
      }
      const form = document.getElementById('book-edit');
      if (!form) return;
      this.form = form;
      this.field = form.elements.nx_input;
      this.box = form.querySelector('.book-box');
      this.lower = form.querySelector('.book-lower');
      this.buttons = form.querySelector('.book-buttons');
      this.text = form.querySelector('.book-input-text');
      this.persons = document.getElementById('book-persons');
      this.personsHref = this.persons.href;
      this.extra = form.querySelector('.book-extra');
      this.warn = form.querySelector('.book-warn');
      this.quest = form.querySelector('.book-quest');
      this.blank = form.querySelector('.book-blank');
      this.official = form.querySelector('.book-official');
      this.ref = form.querySelector('.book-ref');
      this.refButton = document.getElementById('book-ref');
      this.refButton.addEventListener('click', () => this.lookup());
      this.ref.addEventListener('click', ev => {
        const v = ev.target.closest('[data-v]')?.dataset.v;
        if (v) this.insertText(v);
      });
      addEventListener('resize', () => {
        if (this.a) this.place();
        else this.still();
      });
      this.field.addEventListener('input', () => {
        this.changed();
        this.fit();
      });
      if (this.field.tagName === 'TEXTAREA' && typeof autosize === 'function') {
        autosize(this.field);
      }
      document.addEventListener('click', ev => {
        const a = ev.target.closest('#main-content a[data-entry]');
        if (!a || ev.button || ev.ctrlKey || ev.metaKey || ev.shiftKey) return;
        ev.preventDefault();
        this.open(a, null, this.caret(a, ev));
      });
      form.addEventListener('submit', ev => {
        ev.preventDefault();
        this.save();
      });
      form.querySelector('.btn-close').addEventListener('click', () => this.leave());
      this.field.addEventListener('keydown', ev => {
        if (ev.key === 'Enter' && !ev.isComposing) {
          ev.preventDefault();
          const first = ev.shiftKey && this.official?.querySelector('button');
          if (first) this.field.value = first.dataset.name;
          this.save();
        }
      });
      this.official?.addEventListener('click', ev => {
        const v = ev.target.closest('[data-v]')?.dataset.v;
        if (v) return this.insertText(v);
        const name = ev.target.closest('button')?.dataset.name;
        if (!name) return;
        this.field.value = name;
        this.field.dispatchEvent(new Event('input'));
        if (ev.shiftKey) this.save();
        else this.field.focus();
      });
      // anywhere in the editor: the reference sources, its links and buttons
      form.addEventListener('keydown', ev => {
        if (ev.isComposing) return;
        if (ev.key === 'Escape') {
          ev.preventDefault();
          this.leave();
        } else if (ev.altKey && (ev.key === 'ArrowLeft' || ev.key === 'ArrowRight')) {
          ev.preventDefault();
          this.side(ev.key === 'ArrowLeft' ? -1 : 1);
        } else if (ev.key === 'ArrowDown' || ev.key === 'ArrowUp') {
          ev.preventDefault();
          this.move(ev.key === 'ArrowUp' ? -1 : 1);
        }
      });
      const p = new URLSearchParams(location.search);
      const a = document.getElementById('k' + p.get('key'))
        ?.querySelector('a[data-entry]');
      if (a) this.open(a, p.get('s2'));
    },
    entries() {
      return [...document.querySelectorAll(
        '#main-content li:not([hidden]) a[data-entry]')];
    },
    move(step) {
      const all = this.entries();
      const next = all[all.indexOf(this.a) + step];
      if (next) this.open(next);
    },
    side(step) {
      const r = this.a.closest('li').getBoundingClientRect();
      let best = null;
      let bx = Infinity;
      let by = Infinity;
      for (const a of this.entries()) {
        const q = a.closest('li').getBoundingClientRect();
        const dx = step * (q.left - r.left);
        if (dx < r.width / 2) continue;
        const dy = Math.abs(q.top - r.top);
        if (dx < bx - 1 || (dx <= bx + 1 && dy < by)) {
          best = a;
          bx = dx;
          by = dy;
        }
      }
      if (best) this.open(best);
    },
    caret(a, ev) {
      let r = document.caretRangeFromPoint?.(ev.clientX, ev.clientY);
      const p = !r && document.caretPositionFromPoint?.(ev.clientX, ev.clientY);
      if (p) {
        r = document.createRange();
        r.setStart(p.offsetNode, p.offset);
      }
      if (!r || !a.contains(r.startContainer)) return null;
      const pre = document.createRange();
      pre.selectNodeContents(a);
      pre.setEnd(r.startContainer, r.startOffset);
      return pre.toString().trimStart().length;
    },
    unchanged() {
      const v = this.field.value;
      return v === this.original || v.trim() === this.original;
    },
    changed() {
      this.extra.hidden = this.unchanged();
      this.warn.hidden = true;
      if (this.official) this.propose();
    },
    // what the official list tells of a commune written as in it, or its
    // official names; for another place, the entries of the page more
    // frequent and written about the same
    propose() {
      const value = this.field.value.trim();
      const lines = CommunesFr.lines(value);
      const near = lines ? [] : CommunesFr.near(value);
      const n = +this.a.dataset.n;
      const others = lines || near.length ? [] : this.entries()
        .filter(a => +a.dataset.n > n && a !== this.a && this.entry(a) !== value
          && CommunesFr.alike(value, this.entry(a)))
        .map(a => ({ value: this.entry(a), note: a.dataset.n }))
        .sort((x, y) => y.note - x.note).slice(0, 4);
      this.field.classList.toggle('bg-success-subtle', !!lines);
      this.field.classList.toggle('bg-warning-subtle', near.length > 0);
      this.official.hidden = !lines && !near.length && !others.length;
      this.official.classList.toggle('book-lines', !!lines);
      this.official.replaceChildren(...(lines || []).map(parts => {
        const div = document.createElement('div');
        // a name goes in the field where the caret is, as the references
        div.append(...parts.map((t, i) => {
          if (!(i % 2)) return t;
          const span = document.createElement('span');
          span.className = 'book-pick';
          span.dataset.v = t;
          span.title = this.ref.dataset.use;
          span.append(t);
          return span;
        }));
        return div;
      }), ...[...near, ...others].map(e => {
        const b = document.createElement('button');
        b.type = 'button';
        b.className = 'btn btn-link btn-sm p-0 me-3 text-start';
        b.dataset.name = e.value;
        b.title = e.title ?? '';
        b.append((near.includes(e) ? '✓ ' : '') + e.value);
        if (e.note) {
          const note = document.createElement('span');
          note.className = 'ms-1 small text-body-secondary';
          note.textContent = e.note;
          b.append(note);
        }
        return b;
      }));
    },
    entry: a => a.dataset.v ?? a.dataset.entry,
    // the count of an entry tells whether its commune is written as in the
    // official list
    mark(a) {
      const detail = CommunesFr.detail(this.entry(a));
      a.closest('li').classList.toggle('book-valid', detail !== null);
      a.closest('li').querySelector('.book-n').title = detail ?? '';
    },
    open(a, value, pos) {
      this.a?.closest('li').classList.remove('book-current');
      this.a = a;
      const li = a.closest('li');
      li.classList.add('book-current');
      this.original = this.entry(a);
      this.form.elements.key.value = li.id.slice(1);
      this.persons.href = `${this.personsHref}&key=${li.id.slice(1)}`;
      const n = a.dataset.n;
      const label = this.persons.dataset[n === '1' ? 'one' : 'many'].replace('{n}', n);
      this.persons.textContent = n;
      this.persons.title = label;
      this.persons.setAttribute('aria-label', label);
      this.text.textContent = this.original;
      if (this.quest) {
        this.quest.hidden = this.original !== '?';
        this.blank.hidden = this.original === '?' || !('blank' in a.dataset);
      }
      this.hideRef();
      this.field.value = value || this.original;
      this.changed();
      // no scroll for an entry clicked
      const clicked = pos !== undefined;
      if (!clicked) li.scrollIntoView(NEAREST);
      this.place(clicked);
      const at = !value && pos !== null && pos !== undefined
        && a.textContent.trim() === this.original ? pos : this.field.value.length;
      this.field.focus({ preventScroll: true });
      this.field.setSelectionRange(at, at);
    },
    // over the entry; an entry clicked stays under the pointer, although its
    // column closes on the one edited before
    place(clicked) {
      const li = this.a.closest('li');
      const moved = e => this.shifts.get(e) ?? 0;
      const box = li.getBoundingClientRect();
      const text = (li.querySelector('.book-src') ?? this.a).getBoundingClientRect();
      const before = this.column;
      const base = clicked ? moved(li) : before?.left === box.left ? before.base : 0;
      const all = [...this.list.querySelectorAll('h3, li')];
      const at = all.indexOf(li);
      const rest = step => {
        const found = [];
        for (let i = at + step, y = box.top - moved(li); all[i]; i += step) {
          const r = all[i].getBoundingClientRect();
          if (!r.height) continue;
          const top = r.top - moved(all[i]);
          if (step * (top - y) <= 0) break;
          y = top;
          found.push(all[i]);
        }
        return found;
      };
      const y = scrollY + base - moved(li);
      this.column = { li, base, above: rest(-1), below: rest(1), left: box.left, right: box.right,
        top: box.top + y, bottom: box.bottom + y, textLeft: text.left };
      this.lines = 0;
      this.fit();
    },
    // the entries of the column above and below the one edited
    shift(up, down) {
      const { li, base, above, below } = this.column;
      const next = new Map([...above.map(e => [e, base - up]), [li, base],
        ...below.map(e => [e, base + down])]);
      this.shifts.forEach((_, e) => { if (!next.has(e)) e.style.translate = ''; });
      next.forEach((v, e) => {
        if (v !== (this.shifts.get(e) ?? 0)) e.style.translate = v ? `0 ${v}px` : '';
      });
      this.shifts = next;
    },
    still() {
      this.shifts.forEach((_, e) => { e.style.translate = ''; });
      this.shifts.clear();
      this.column = null;
    },
    // the field as wide as the entry, or as its text when it has one line; its
    // buttons after it, else before it, else after a narrower field; its lines
    // under it, or over it near the bottom of the window
    fit() {
      const { form, field, box, lower, buttons, column } = this;
      const rem = parseFloat(getComputedStyle(document.documentElement).fontSize);
      form.hidden = false;
      const cs = getComputedStyle(field);
      const px = name => parseFloat(cs[name]);
      const pad = parseFloat(getComputedStyle(box).paddingLeft);
      const left = column.textLeft - px('borderLeftWidth') - px('paddingLeft') - pad;
      let w = column.right + pad - left;
      if (field.tagName !== 'TEXTAREA') {
        const ctx = (this.ctx ??= document.createElement('canvas').getContext('2d'));
        ctx.font = `${cs.fontWeight} ${cs.fontSize} ${cs.fontFamily}`;
        w = Math.max(w, Math.ceil(ctx.measureText(field.value).width) + 2 + px('paddingLeft')
          + px('paddingRight') + px('borderLeftWidth') + px('borderRightWidth') + 2 * pad);
      }
      const end = document.documentElement.clientWidth - rem / 2;
      const room = buttons.offsetWidth;
      const before = end - left - w < room && left - rem / 2 >= room;
      form.dataset.side = before ? 'before' : 'after';
      form.style.width = Math.min(w, end - left - (before ? 0 : room)) + 'px';
      form.style.left = scrollX + left + 'px';
      if (field.tagName === 'TEXTAREA' && typeof autosize === 'function') {
        autosize.update(field);
      }
      // the room only grows, for the entries not to move at each letter
      const lines = this.lines = Math.max(this.lines, lower.offsetHeight);
      const gap = rem / 8;
      const row = field.offsetHeight + 2 * pad;
      const under = column.top + gap;
      const over = column.bottom - gap - row;
      const up = under + row + lines > scrollY + innerHeight && over - lines > scrollY;
      form.classList.toggle('book-up', up);
      form.style.top = (up ? over : under) + 'px';
      form.style.height = row + 'px';
      this.shift(up ? column.top - over + lines + gap : 0,
        up ? 0 : Math.max(0, under + row + lines + gap - column.bottom));
      this.spread();
    },
    // the reference sources under the editor, from its left: one column, then
    // a second and a third one, then the whole window while they are higher
    // than a third of it; they never get narrower as the sources answer
    spread() {
      if (this.ref.hidden) return;
      const { form, box, ref } = this;
      const rem = parseFloat(getComputedStyle(document.documentElement).fontSize);
      const room = document.documentElement.clientWidth - 2 * rem;
      const widths = [25, 50, 75].map(n => n * rem).filter(w => w < room);
      const width = widths.concat(room).find(w => {
        ref.style.width = w + 'px';
        return ref.scrollHeight <= innerHeight / 3;
      }) ?? room;
      const { left } = form.getBoundingClientRect();
      ref.style.top = (form.classList.contains('book-up') ? form : box).offsetHeight + 'px';
      ref.style.left = Math.max(rem, Math.min(left, rem + room - width)) - left + 'px';
    },
    hideRef() {
      this.ref.hidden = true;
      this.ref.replaceChildren();
      this.refButton.setAttribute('aria-expanded', 'false');
    },
    leave() {
      const a = this.close();
      if (a?.isConnected) a.focus({ preventScroll: true });
    },
    close() {
      const a = this.a;
      if (!a) return;
      this.a = null;
      a.closest('li').classList.remove('book-current');
      this.form.hidden = true;
      this.shift(0, 0);
      return a;
    },
    // the semi-public persons renamed by the change
    personList(persons) {
      const ul = document.createElement('ul');
      ul.className = 'mb-0 ps-3 overflow-auto';
      ul.style.maxHeight = '10rem';
      persons.forEach(p => {
        const link = document.createElement('a');
        link.href = p.url;
        link.target = '_blank';
        link.rel = 'noopener';
        link.textContent = p.name;
        const li = document.createElement('li');
        li.append(link);
        ul.append(li);
      });
      return ul;
    },
    save() {
      const a = this.a;
      const form = this.form;
      const value = this.field.value.trim();
      if (!value || this.unchanged()) {
        this.move(1);
        return;
      }
      if (form.dataset.busy) return;
      form.dataset.busy = '1';
      const body = new URLSearchParams(new FormData(form));
      body.set('nx_input', value);
      body.set('ajax', '1');
      if (!this.warn.hidden) body.set('confirm', 'on');
      fetch(form.action, {
        method: 'POST',
        headers: { 'Accept': 'application/json' },
        body })
        .then(r => r.ok ? r.json() : Promise.reject(r.status))
        .then(data => {
          delete form.dataset.busy;
          if (data.confirm) {
            if (this.a !== a) {
              notify('danger', data.message);
              return;
            }
            this.warn.textContent = data.message;
            if (data.persons?.length) this.warn.append(this.personList(data.persons));
            this.warn.hidden = false;
            this.fit();
            return;
          }
          if (!data.success) {
            notify('danger', data.message || form.dataset.error);
            return;
          }
          notify('success', toast(data.label, data.before, data.after));
          const here = this.a === a;
          const all = this.entries();
          const next = all[all.indexOf(a) + 1];
          this.update(a, data);
          if (!here) return;
          if (next?.isConnected) this.open(next);
          else this.leave();
        })
        .catch(err => {
          delete form.dataset.busy;
          console.error('m=MOD_DATA_OK', err);
          notify('danger', form.dataset.error);
        });
    },
    update(a, data) {
      const li = a.closest('li');
      const after = this.follower(li);
      const ul = li.parentElement;
      const head = li.previousElementSibling;
      const other = document.getElementById('k' + data.key);
      if (data.place === null || (other && other !== li)) {
        if (other) {
          other.querySelector('a[data-entry]').dataset.n = data.records;
          other.querySelector('.book-n').textContent = data.records;
        }
        li.remove();
      } else {
        this.insert(li, data.place);
        li.id = 'k' + data.key;
        const u = new URL(a.href);
        u.searchParams.set('key', data.key);
        a.href = u;
        a.dataset.entry = data.entry;
        a.dataset.n = data.records;
        li.querySelector('.book-n').textContent = data.records;
        if (data.after === data.entry) delete a.dataset.v;
        else a.dataset.v = data.after;
        (a.nextElementSibling ?? a).textContent = data.entry;
        if (this.official) this.mark(a);
      }
      if (this.form.elements.data.value === 'place') {
        [li, this.follower(li), after].forEach(e => e?.isConnected && this.layout(e));
      }
      if (head?.classList.contains('book-head')
        && !head.nextElementSibling?.querySelector('a[data-entry]')) {
        head.remove();
      }
      if (!ul.querySelector('a[data-entry]')) {
        ul.previousElementSibling.remove();
        ul.remove();
      }
      if (!document.querySelector('#main-content a[data-entry]')) {
        location.href = data.url;
      }
    },
    follower(li, side = 'next') {
      let e = li[side + 'ElementSibling'];
      while (e?.classList.contains('book-head')) e = e[side + 'ElementSibling'];
      return e;
    },
    // a place as the server writes it: its subplace under it, or under the
    // entry before of the same place
    layout(li) {
      const split = li => {
        const v = li?.querySelector('a[data-entry]')?.dataset.entry ?? '';
        const m = /^\[([^\]]*)\] *[-–—] *(?=\S)/.exec(v);
        return m ? [v.slice(m[0].length), m[1]] : [v, ''];
      };
      const span = (cls, text) => {
        const e = document.createElement('span');
        e.className = cls;
        e.textContent = text;
        return e;
      };
      const [place, sub] = split(li);
      const under = sub && split(this.follower(li, 'previous'))[0] === place;
      const text = sub && span('d-inline-block ms-4', sub);
      li.querySelector('a[data-entry]').replaceChildren(...(!sub ? [place]
        : under ? [span('visually-hidden', place + ' ('), ' ', text, ' ', span('visually-hidden', ')')]
          : [place, document.createElement('br'), text]));
    },
    insert(li, { ini, prev, head }) {
      const ul = document.getElementById('_' + ini)?.nextElementSibling;
      let at = prev && document.getElementById('k' + prev);
      if (!ul || (prev && !at)) return;
      if (head) {
        const next = at ? at.nextElementSibling : ul.firstElementChild;
        let h = at;
        while (h && !h.classList.contains('book-head')) h = h.previousElementSibling;
        if (next?.classList.contains('book-head') && next.textContent === head) at = next;
        else if (h?.textContent !== head) {
          const n = document.createElement('li');
          n.className = 'book-head';
          n.textContent = head;
          if (at) at.after(n);
          else ul.prepend(n);
          at = n;
        }
      }
      if (at) at.after(li);
      else ul.prepend(li);
    },
    lookup() {
      const a = this.a;
      const value = this.field.value.trim();
      if (!a || !value) return;
      if (!this.ref.hidden && value === this.searched) {
        this.hideRef();
        return;
      }
      this.searched = value;
      const { terms, parts } = PlaceRef.sources(value, {
        data: this.form.elements.data.value,
        inverted: 'inverted' in this.ref.dataset,
        lang: document.documentElement.lang || 'en',
        labels: this.ref.dataset
      });
      const icon = this.refButton.firstElementChild;
      icon.className = 'spinner-border spinner-border-sm';
      PlaceRef.collect(parts, (groups, pending) => {
        if (this.a === a) this.show(groups, terms, pending);
      })
        .catch(err => {
          console.error('reference sources', err);
          if (this.a === a) notify('danger', this.form.dataset.error);
        })
        .finally(() => { icon.className = 'fa fa-globe'; });
    },
    // [pending]: some sources have not answered yet
    show(groups, terms, pending) {
      const { none } = this.ref.dataset;
      const el = (tag, cls = '', ...kids) => {
        const e = document.createElement(tag);
        e.className = cls;
        e.append(...kids);
        return e;
      };
      const nodes = PlaceRef.nodes(groups, terms, this.ref.dataset);
      if (!nodes.length && pending) return;
      const first = this.ref.hidden;
      this.ref.replaceChildren(el('div', 'book-ref-cols', ...(nodes.length ? nodes : [none])));
      this.ref.hidden = false;
      this.refButton.setAttribute('aria-expanded', 'true');
      this.spread();
      if (first) this.ref.scrollIntoView(NEAREST);
    },
    insertText(v) {
      const f = this.field;
      f.setRangeText(v, f.selectionStart, f.selectionEnd, 'end');
      f.dispatchEvent(new Event('input'));
      f.focus();
    },
    filter(q) {
      this.close();
      this.still();
      const norm = s => s.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase()
        .replace(/[œæßøłđ’]/g, c => LETTERS[c]);
      const n = norm(q.trim());
      const base = norm(this.prefix ?? '');
      for (const ul of document.querySelectorAll('#main-content ul')) {
        let shown = false;
        let head = null;
        for (const li of ul.children) {
          const a = li.querySelector('a[data-entry]');
          if (!a) {
            head = li;
            head.hidden = true;
            continue;
          }
          li.hidden = n !== base && !norm(this.entry(a)).includes(n);
          if (li.hidden) continue;
          shown = true;
          if (head) head.hidden = false;
        }
        ul.hidden = ul.previousElementSibling.hidden = !shown;
      }
    }
  };

  const updateData = {
    init() {
      try {
        this.keyboardNavigation();
        this.removeLoadingOverlay();
        this.autoSelectLink();
        this.helpPopover();
        this.searchFocus();
        this.balanceIndex();
        this.fitColumns();
        BookEdit.init();
      } catch (e) {
        console.error('updateData init failed:', e);
      }
    },

    keyboardNavigation() {
      const navbar = document.getElementById('fixed-nav');
      const book = document.getElementById('book');
      if (navbar && book) {
        book.style.scrollPaddingTop = (navbar.offsetHeight + 4) + 'px';
      }

      const linkTrm = document.querySelectorAll('.sub-char');
      const linkAdd = document.querySelectorAll('.sup-char');
      let iTrm = -1, iAdd = -1;

      const keyActions = new Map([
        ['t', () => {
          const len = linkTrm.length;
          if (len === 0) return;
          if (iTrm === -1) {
            iTrm = len - 1;
          } else {
            linkTrm[iTrm].blur();
            iTrm = (iTrm + len - 1) % len;
          }
          linkTrm[iTrm].focus();
        }],
        ['d', () => {
          const len = linkAdd.length;
          if (len === 0) return;
          if (iAdd === -1) {
            iAdd = 0;
          } else {
            linkAdd[iAdd].blur();
            iAdd = (iAdd + 1) % len;
          }
          linkAdd[iAdd].focus();
        }]
      ]);

      const inputTags = new Set(['input', 'textarea']);
      document.addEventListener('keydown', (event) => {
        const action = keyActions.get(event.key);
        if (action && !event.ctrlKey && !event.metaKey
          && (event.altKey || !inputTags.has(event.target.tagName.toLowerCase()))) {
          event.preventDefault();
          action();
        }
      });
    },

    helpPopover() {
      const btn = document.getElementById('book-help');
      if (!btn) return;
      new bootstrap.Popover(btn, {
        html: true,
        trigger: 'focus',
        placement: 'bottom',
        content: () => btn.nextElementSibling.innerHTML,
        allowList: { ...bootstrap.Tooltip.Default.allowList, kbd: [] },
        popperConfig: config => ({
          ...config,
          modifiers: [...config.modifiers,
            { name: 'preventOverflow', options: { padding: 16 } }]
        })
      });
    },

    searchFocus() {
      const input = document.getElementById('book-filter');
      input?.addEventListener('focus', () => {
        input.setSelectionRange(input.value.length, input.value.length);
      });
    },

    balanceIndex() {
      const box = document.getElementById('book-index');
      const n = box?.querySelectorAll('a').length;
      if (!n) return;
      const fit = () => {
        box.style.removeProperty('--cols');
        const max = getComputedStyle(box).gridTemplateColumns.split(' ').length;
        box.style.setProperty('--cols', Math.ceil(n / Math.ceil(n / max)));
      };
      fit();
      addEventListener('resize', fit);
    },

    // columns wide enough for most entries (8 out of 10): fewer columns for
    // long names, the width of the stylesheet for short ones
    fitColumns() {
      const box = document.querySelector('#main-content.list-columns');
      const l = box ? [...box.querySelectorAll('a[data-entry]')]
        .map(a => a.dataset.entry.length).sort((x, y) => x - y) : [];
      if (!l.length) return;
      const w = getComputedStyle(box).getPropertyValue('--colw').trim();
      box.style.setProperty('--colw',
        `max(${w}, ${l[Math.floor(l.length * 0.8)]}ch + 3em)`);
    },

    removeLoadingOverlay() {
      const urlParams = new URLSearchParams(window.location.search);
      if (urlParams.has('key') || !urlParams.has('s1')) {
        const overlay = document.getElementById('loading-overlay');
        if (overlay) overlay.style.display = 'none';
      }
    },

    // localStorage may throw in private browsing.
    _lsGet(key) {
      try { return localStorage.getItem(key); } catch { return null; }
    },
    _lsSet(key, value) {
      try { localStorage.setItem(key, value); } catch { /* ignore */ }
    },
    _lsRemove(key) {
      try { localStorage.removeItem(key); } catch { /* ignore */ }
    },

    _safeDecode(value) {
      try { return decodeURIComponent(value); } catch { return value; }
    },

    // Auto-select link based on URL parameters.
    // Fallback on book view if s1 not found, with warning.
    autoSelectLink() {
      const urlParams = new URLSearchParams(window.location.search);

      if (urlParams.has('s1') || urlParams.has('s2')) {
        if (urlParams.has('key')) return; // already editing an entry

        const s1Param = urlParams.get('s1');
        const s2Param = urlParams.get('s2');
        const sParam  = urlParams.get('s');
        const value   = s1Param || sParam;

        if (value && value.trim()) {
          const decodedValue = this._safeDecode(value);
          const link = Array.from(
            document.querySelectorAll('a[data-entry]')
          ).find(
            a => a.getAttribute('data-entry') === decodedValue && a.href.includes('key=')
          );

          if (link) {
            window.location.href = s2Param
              ? `${link.href}&s2=${encodeURIComponent(this._safeDecode(s2Param))}`
              : link.href;
          } else {
            if (decodedValue.trim()) {
              this._lsSet('notFoundValue', decodedValue);
            }
            urlParams.delete('s1');
            urlParams.delete('s2');
            // s1 takes precedence over s
            if (s1Param) urlParams.set('s', s1Param);
            window.location.href = window.location.pathname + '?' + urlParams.toString();
          }
        } else {
          urlParams.delete('s1');
          urlParams.delete('s2');
          window.location.href = window.location.pathname + '?' + urlParams.toString();
        }
      } else {
        const notFoundValue = this._lsGet('notFoundValue');
        if (notFoundValue && notFoundValue.trim()) {
          const valueSpan   = document.getElementById('notfound-value');
          const notFoundDiv = document.getElementById('notfound-warning');
          if (valueSpan && notFoundDiv) {
            valueSpan.textContent = notFoundValue;
            notFoundDiv.classList.remove('d-none');
          }
        }
        this._lsRemove('notFoundValue');
      }
    }
  };
  document.addEventListener('DOMContentLoaded', () => updateData.init());
})();
