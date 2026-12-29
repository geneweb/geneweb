(function () {
    'use strict';
    if (typeof window.PersonPicker !== 'undefined') return;

    function debounce(fn, ms) {
        let t;
        return function () {
            const ctx = this, args = arguments;
            clearTimeout(t);
            t = setTimeout(() => fn.apply(ctx, args), ms);
        };
    }

    function url(qs) {
        const base = window.GW && GW.prefix || '';
        const sep = base.endsWith('?') || base.endsWith('&') ? '' :
                    base.indexOf('?') >= 0 ? '&' : '?';
        return base + sep + qs;
    }

    function endpoint(qs) {
        return fetch(url('m=PNOC_LOOKUP&' + qs))
            .then(r => r.ok && (r.headers.get('content-type') || '').indexOf('json') >= 0
                ? r.json() : [])
            .catch(() => []);
    }

    function lookup(q, limit) {
        return endpoint('q=' + encodeURIComponent(q) +
            '&n=' + (limit || 20))
            .then(r => Array.isArray(r) ? { persons: [], truncated: false } : r);
    }

    // The person of a key { fn, sn, oc } or of an index { i }, else null
    function find(who) {
        return endpoint('exact=1&' + new URLSearchParams(who))
            .then(arr => arr.length > 0 ? arr[0] : null);
    }

    function checkExact(fn, sn, oc) {
        return fn && sn ? find({ fn, sn, oc: oc || 0 }) : Promise.resolve(null);
    }

    // The key { fn, sn, oc } or the index { i } of the person of a link: a
    // wiki link [[fn/sn/oc/text]], the URL of one of its pages, or only the
    // parameters of this URL; null for any other text
    function parseLink(s) {
        const t = s.trim();
        const wiki = t.match(/^\[\[([^[\]]+)\]\]$/);
        if (wiki) {
            const [fn, sn, oc] = wiki[1].split('/').map(w => w.trim());
            return fn && sn ? { fn, sn, oc: Number(oc) || 0 } : null;
        }
        const params = new URLSearchParams(
            t.replace(/^[^?]*\?|#.*$/g, '').replaceAll(';', '&'));
        // ip: the person of the URL of a family, whose index is i
        const i = params.get('ip') || params.get('i');
        if (i) return { i };
        const fn = params.get('p');
        const sn = params.get('n');
        return fn && sn ? { fn, sn, oc: Number(params.get('oc')) || 0 } : null;
    }

    // Paste event e of a field of the key of a person: a link is not pasted
    // as text but gives its person to fill(p, found). A link may be wrong:
    // p has then only the key read in it, or its text as first name
    function paste(e, fill) {
        const text = e.clipboardData.getData('text').trim();
        const link = parseLink(text);
        if (!link) return;
        e.preventDefault();
        find(link).then(p =>
            fill(p || { fn: text, sn: '', oc: 0, ...link }, !!p));
    }

    // [[fn/sn]], [[fn/sn/oc]] or [[fn/sn/oc/text]], as in the menubar
    function wikiKey(p, text) {
        return '[[' + p.fn + '/' + p.sn +
            (text ? '/' + p.oc + '/' + text : p.oc ? '/' + p.oc : '') + ']]';
    }

    // Search dialog of person_picker.txt, a Bootstrap modal, or inside a
    // native <dialog> on a page without Bootstrap (fanchart)
    let dialog = null;
    let native = null;
    let onPicked = null;
    let picked = null;
    let seq = 0;
    // index of the person edited by the person form, which cannot be picked
    let self = null;

    function hide() {
        if (native) native.close();
        else bootstrap.Modal.getOrCreateInstance(dialog).hide();
    }

    // after the focus trap of the dialog is released
    function onHidden() {
        if (picked && onPicked)
            onPicked(picked, dialog.querySelector('.pp-text').value.trim());
        picked = null;
    }

    function ind(p) {
        const node = document.getElementById('pp-ind')
            .content.firstElementChild.cloneNode(true);
        const pick = node.querySelector('.pp-pick');
        const isSelf = self !== null && String(p.i) === self;
        pick.ariaLabel = pick.title + ', ' + p.name;
        // the key of the person heads the tooltips: its occurrence number
        // tells homonyms apart, the URL often showing only the index
        const key = p.fn === undefined ? '' : p.fn + '.' + p.oc + ' ' + p.sn + '\n';
        pick.title = key + pick.title;
        // a relative without key fields cannot be picked, nor any person
        // when browsing (no callback), nor the person edited, greyed and
        // marked by an asterisk
        if (p.fn === undefined || !onPicked) pick.remove();
        else if (isSelf) {
            pick.disabled = true;
            node.classList.add('opacity-50');
        } else pick.addEventListener('click', () => {
            picked = p;
            hide();
        });
        const name = node.querySelector('.pp-name');
        name.textContent = isSelf ? p.name + ' *' : p.name;
        name.href = url(p.acc);
        name.title = key + name.title;
        const dates = node.querySelector('.pp-dates');
        if (!p.dates) dates.remove();
        else {
            dates.textContent = p.dates;
            if (dates.tagName === 'A') {
                dates.href = url('m=MOD_IND&i=' + p.i);
                dates.title = key + dates.title;
            }
        }
        return node;
    }

    function render(res, short) {
        const row = document.getElementById('pp-row').content.firstElementChild;
        dialog.querySelector('tbody').replaceChildren(...res.persons.map(p => {
            const tr = row.cloneNode(true);
            tr.querySelector('.pp-self').append(ind(p));
            if (p.father) tr.querySelector('.pp-father').append(ind(p.father));
            if (p.mother) tr.querySelector('.pp-mother').append(ind(p.mother));
            tr.querySelector('.pp-spouses').append(...p.spouses.map(ind));
            return tr;
        }));
        dialog.querySelector('.pp-results').classList.toggle('d-none', short);
        dialog.querySelector('.pp-none').classList.toggle('d-none',
            short || res.persons.length > 0);
        dialog.querySelector('.pp-truncated').classList.toggle('d-none',
            !res.truncated);
        dialog.querySelector('.pp-help').classList.toggle('d-none',
            res.persons.length === 0 || !onPicked);
    }

    function search() {
        const q = dialog.querySelector('.pp-query').value.trim();
        const n = ++seq;
        // a link key is searched once complete
        if (q.length < 2 || q.startsWith('[[') && !q.endsWith(']]')) {
            render({ persons: [], truncated: false }, true);
            return;
        }
        const link = parseLink(q);
        (link ? find(link).then(p => ({ persons: p ? [p] : [], truncated: false }))
            : lookup(q, 200))
            .then(res => { if (n === seq) render(res, false); });
    }

    // text: initial link text, shown in a second input when given
    function open(query, onPick, text) {
        if (!dialog) {
            dialog = document.getElementById('pp-modal');
            if (!dialog) return;
            const input = dialog.querySelector('.pp-query');
            input.addEventListener('input', debounce(search, 250));
            input.addEventListener('keydown', e => {
                if (e.key === 'Enter') {
                    e.preventDefault();
                    search();
                } else if (e.key === 'Escape' && native) {
                    // it would only empty the field
                    e.preventDefault();
                    hide();
                }
            });
            native = dialog.closest('dialog');
            if (native) {
                dialog.removeAttribute('aria-hidden');
                dialog.querySelector('.btn-close').addEventListener('click', hide);
                // a click beside the content, on the backdrop
                native.addEventListener('click', e => { if (e.target === native) hide(); });
                native.addEventListener('close', onHidden);
            } else {
                dialog.addEventListener('shown.bs.modal', () => input.select());
                dialog.addEventListener('hidden.bs.modal', onHidden);
            }
        }
        onPicked = onPick;
        picked = null;
        self = document.querySelector('#updind input[name="i"]')?.value ?? null;
        if (query !== undefined) dialog.querySelector('.pp-query').value = query;
        const textInput = dialog.querySelector('.pp-text');
        textInput.parentElement.classList.toggle('d-none', text === undefined);
        textInput.value = text || '';
        search();
        if (native) {
            native.showModal();
            dialog.querySelector('.pp-query').select();
        } else bootstrap.Modal.getOrCreateInstance(dialog).show();
    }

    function flashValid(el) {
        el.classList.add('row-valid-flash');
        setTimeout(() => el.classList.remove('row-valid-flash'), 900);
    }

    function bindGroup(opts) {
        const { fn, sn, oc, gate, link, pick } = opts;
        if (!fn || !sn || !oc) return;
        if (gate && gate.dataset.pnocBound) return;
        if (gate) gate.dataset.pnocBound = '1';
        const inputs = [fn, sn, oc];
        const isActive = () => !gate || gate.value === 'link';

        function paint(state) {
            const invalid = state === 'invalid';
            const flash = state === 'flash';
            inputs.forEach(el => {
                el.classList.toggle('row-invalid', invalid);
                if (flash) flashValid(el);
            });
            if (link) {
                link.classList.toggle('disabled', invalid);
                link.classList.toggle('opacity-50', invalid);
                if (invalid) {
                    link.setAttribute('aria-disabled', 'true');
                    link.setAttribute('tabindex', '-1');
                } else {
                    link.removeAttribute('aria-disabled');
                    link.removeAttribute('tabindex');
                }
            }
        }

        function run(flash) {
            const f = fn.value.trim();
            const s = sn.value.trim();
            const o = (oc.value || '0').trim() || '0';
            if (!isActive() || !f || !s) {
                paint('neutral');
                if (gate) delete gate.dataset.pnocChecked;
                return Promise.resolve();
            }
            const sig = f + '|' + s + '|' + o;
            if (gate && gate.dataset.pnocChecked === sig) {
                return Promise.resolve();
            }
            return checkExact(f, s, o).then(p => {
                const ok = !!p;
                if (gate) gate.dataset.pnocChecked = sig;
                paint(ok ? (flash ? 'flash' : 'valid') : 'invalid');
            });
        }

        function fill(p, found) {
            fn.value = p.fn;
            sn.value = p.sn;
            oc.value = p.oc;
            const sex = oc.closest('.sex-occ')?.querySelector('select');
            if (sex && p.sex !== undefined) {
                sex.value = ['M', 'F', 'N'][p.sex];
                sex.dispatchEvent(new Event('change', { bubbles: true }));
            }
            inputs.forEach(el => el.dispatchEvent(new Event('change', { bubbles: true })));
            if (gate) {
                gate.dataset.pnocChecked = p.fn + '|' + p.sn + '|' + p.oc;
                if (gate.value !== 'link') {
                    gate.value = 'link';
                    gate.dispatchEvent(new Event('change', { bubbles: true }));
                }
            }
            if (link && found) link.href = link.dataset.href = url('m=MOD_IND&i=' + p.i);
            paint(found ? 'flash' : 'invalid');
        }

        inputs.forEach(el => {
            el.addEventListener('focusout', () => run(true));
            el.addEventListener('paste', e => paste(e, fill));
        });
        if (gate) gate.addEventListener('change', e => run(e.isTrusted));
        // the surname, first names and occurrence number typed as query,
        // else the last one
        if (pick) pick.addEventListener('click', () => {
            const s = sn.value.trim();
            const o = oc.value.trim();
            open(s ? s + '/' + fn.value.trim() + (o && o !== '0' ? '/' + o : '')
                : undefined, p => fill(p, true));
        });
        run(false);
    }

    function autoBindGroups(root = document) {
        root.querySelectorAll('select[id$="_p_selct"]').forEach(gate => {
            const pre = gate.id.slice(0, -'_p_selct'.length);
            bindGroup({
                fn: document.getElementById(pre + '_fn'),
                sn: document.getElementById(pre + '_sn'),
                oc: document.getElementById(pre + '_occ'),
                gate,
                link: document.getElementById(pre + '_p_selct_mod'),
                pick: document.getElementById(pre + '_p_selct_pick')
            });
        });
    }

    /**
     * Parses a GeneWeb key string. Three formats:
     *  - "fn.occ sn"  (canonical)
     *  - "fn.occ.sn"  (name of the key directory of the carrousel)
     *  - "fn sn"      (last-space split, oc=0)
     * The bare fallback does not consult base particles, so
     * "de la Croix" parses as fn="de la" sn="Croix". Users with
     * particle surnames should use the canonical form.
     */
    function parseGeneWebKey(s) {
        if (!s) return null;
        const t = s.trim();
        if (!t) return null;
        const m = t.match(/^(.+)\.(\d+)\s+(.+)$/);
        if (m) return {
            fn: m[1].trim(), oc: parseInt(m[2], 10), sn: m[3].trim()
        };
        const d = t.match(/^(.+)\.(\d+)\.(\S.*)$/);
        if (d) return {
            fn: d[1].trim(), oc: parseInt(d[2], 10), sn: d[3].trim()
        };
        const sp = t.lastIndexOf(' ');
        if (sp < 0) return null;
        const fn = t.substring(0, sp).trim();
        const sn = t.substring(sp + 1).trim();
        if (!fn || !sn) return null;
        return { fn, sn, oc: 0 };
    }

    window.PersonPicker = {
        open, url, lookup, checkExact, paste, wikiKey, parseGeneWebKey, bindGroup,
        bindGroups: autoBindGroups
    };

    if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', () => autoBindGroups());
    } else {
        autoBindGroups();
    }
})();