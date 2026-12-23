/* global PlaceRef */
(() => {
  const { notify, toast } = InplaceEdit;
  const BookEdit = {
    a: null,
    init() {
      const filter = document.getElementById('book-filter');
      this.prefix = filter?.value;
      filter?.addEventListener('input', () => this.filter(filter.value));
      const form = document.getElementById('book-edit');
      if (!form) return;
      this.form = form;
      this.field = form.elements.nx_input;
      this.text = form.querySelector('.book-input-text');
      this.persons = document.getElementById('book-persons');
      this.personsHref = this.persons.href;
      this.extra = form.querySelector('.book-extra');
      this.warn = form.querySelector('.book-warn');
      this.quest = form.querySelector('.book-quest');
      this.blank = form.querySelector('.book-blank');
      this.ref = form.querySelector('.book-ref');
      this.refButton = document.getElementById('book-ref');
      this.refButton.addEventListener('click', () => this.lookup());
      this.ref.addEventListener('click', ev => {
        const v = ev.target.closest('[data-v]')?.dataset.v;
        if (v) this.insertText(v);
      });
      addEventListener('resize', () => { if (this.a) this.fit(); });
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
      form.querySelector('.btn-close').addEventListener('click', () => this.close());
      this.field.addEventListener('keydown', ev => {
        if (ev.key === 'Enter' && !ev.isComposing) {
          ev.preventDefault();
          this.save();
        }
      });
      // anywhere in the editor: the reference sources, its links and buttons
      form.addEventListener('keydown', ev => {
        if (ev.isComposing) return;
        if (ev.key === 'Escape') {
          ev.preventDefault();
          this.close();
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
    },
    open(a, value, pos) {
      this.a?.closest('li').classList.remove('book-current');
      this.a = a;
      const li = a.closest('li');
      li.classList.add('book-current');
      this.original = a.dataset.v ?? a.dataset.entry;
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
      li.scrollIntoView({ block: 'nearest' });
      this.place(li.querySelector('.book-src') ?? a);
      const at = !value && pos !== null && pos !== undefined
        && a.textContent.trim() === this.original ? pos : this.field.value.length;
      this.field.focus({ preventScroll: true });
      this.field.setSelectionRange(at, at);
    },
    place(anchor) {
      const { form, field } = this;
      const rem = parseFloat(getComputedStyle(document.documentElement).fontSize);
      form.style.width = innerWidth - 2 * rem + 'px';
      form.hidden = false;
      this.min = Math.max(anchor.closest('li').offsetWidth
        + form.offsetWidth - field.offsetWidth, innerWidth / 3);
      const cs = getComputedStyle(field);
      const fr = form.getBoundingClientRect();
      const ir = field.getBoundingClientRect();
      const ar = anchor.getBoundingClientRect();
      this.left = ar.left - (ir.left - fr.left)
        - parseFloat(cs.borderLeftWidth) - parseFloat(cs.paddingLeft);
      const top = ar.top - (ir.top - fr.top)
        - parseFloat(cs.borderTopWidth) - parseFloat(cs.paddingTop);
      form.style.top = scrollY + top + 'px';
      this.fit();
      form.scrollIntoView({ block: 'nearest' });
    },
    fit() {
      const { form, field } = this;
      const rem = parseFloat(getComputedStyle(document.documentElement).fontSize);
      const cs = getComputedStyle(field);
      const ctx = (this.ctx ??= document.createElement('canvas').getContext('2d'));
      ctx.font = `${cs.fontWeight} ${cs.fontSize} ${cs.fontFamily}`;
      const need = Math.ceil(ctx.measureText(field.value).width) + 2
        + parseFloat(cs.paddingLeft) + parseFloat(cs.paddingRight)
        + parseFloat(cs.borderLeftWidth) + parseFloat(cs.borderRightWidth)
        + form.offsetWidth - field.offsetWidth;
      const w = Math.min(Math.max(this.min, need), innerWidth - 2 * rem);
      form.style.width = w + 'px';
      form.style.left = scrollX + Math.min(Math.max(this.left, rem), innerWidth - w - rem) + 'px';
      if (field.tagName === 'TEXTAREA' && typeof autosize === 'function') {
        autosize.update(field);
      }
      this.spread();
    },
    // the reference sources under the field, as wide as the editor, across
    // the width of the window when they hold more than a few lines
    spread() {
      if (this.ref.hidden) return;
      const rem = parseFloat(getComputedStyle(document.documentElement).fontSize);
      const style = this.ref.style;
      style.left = -this.form.clientLeft + 'px';
      style.width = this.form.offsetWidth + 'px';
      if (this.ref.scrollHeight <= 12 * rem) return;
      const left = this.form.getBoundingClientRect().left + this.form.clientLeft;
      style.left = rem - left + 'px';
      style.width = document.documentElement.clientWidth - 2 * rem + 'px';
    },
    hideRef() {
      this.ref.hidden = true;
      this.ref.replaceChildren();
      this.refButton.setAttribute('aria-expanded', 'false');
    },
    close() {
      const a = this.a;
      if (!a) return;
      this.a = null;
      a.closest('li').classList.remove('book-current');
      this.form.hidden = true;
      if (a.isConnected) a.focus();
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
            this.warn.hidden = false;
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
          else this.close();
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
      if (first) this.ref.scrollIntoView({ block: 'nearest' });
    },
    insertText(v) {
      const f = this.field;
      f.setRangeText(v, f.selectionStart, f.selectionEnd, 'end');
      f.dispatchEvent(new Event('input'));
      f.focus();
    },
    filter(q) {
      const norm = s => s.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase();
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
          li.hidden = n !== base && !norm(a.dataset.v ?? a.dataset.entry).includes(n);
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
        content: btn.nextElementSibling.innerHTML,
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
