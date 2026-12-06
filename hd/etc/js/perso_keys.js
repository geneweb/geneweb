/* Keys of the person page, as in templm, without modifier and outside the
 * fields, by physical position (KeyboardEvent.code) so that they keep their
 * place on every layout (named here on azerty, then bépo).
 * Digits 1 to 0, of the top row or the numeric keypad, focus the links of
 * the relatives listed in #perso_nav: 1
 * the siblings, 2 to 7 the ancestors of Sosa 2 to 7, 8 the children, 9 the
 * ancestors, 0 the spouses, the same key going on to the next one.
 * Letters click the menu bar links of an access key (LINKS).
 */
(() => {
  'use strict';

  const data = document.getElementById('perso_nav');
  if (!data) return;
  const rel = JSON.parse(data.textContent);
  const list = s => s.trim().split(/\s+/).filter(i => i && i !== rel.self);
  const anc = rel.anc.trim().split(/\s+/);
  const GROUPS = {
    Digit1: list(rel.sib),
    Digit8: list(rel.chi),
    Digit9: anc.filter(i => i !== '-'),
    Digit0: list(rel.spo)
  };
  const SOSA = { Digit2: 0, Digit3: 1, Digit4: 2, Digit5: 3, Digit6: 4, Digit7: 5 };
  // Access key of the menu bar link clicked: A (B) and P (J) modify the
  // person, Q (A) adds a family, S (U) and F (E) modify the first family,
  // G (,) and H (C) the second and third ones, L (R) adds parents, D (I)
  // the last diff, I (D) the image, R (O) the relationship, Y (^) the tree.
  const LINKS = {
    KeyQ: 'P', KeyP: 'P', KeyA: 'A', KeyS: 'F', KeyF: 'F', KeyG: 'G',
    KeyH: 'H', KeyL: 'L', KeyD: 'D', KeyI: 'I', KeyR: 'R', KeyY: 'Y'
  };

  const link = i => document.querySelector(`a[data-i="${i}"]`);

  /** Focuses the link of the person after the focused one in the indexes
   * ids, else of the first one. */
  function cycle(ids) {
    const links = ids.map(link).filter(Boolean);
    const k = links.findIndex(a => a.dataset.i === document.activeElement?.dataset?.i);
    links[(k + 1) % links.length]?.focus();
  }

  document.addEventListener('keydown', ev => {
    if (ev.altKey || ev.ctrlKey || ev.metaKey) return;
    if (ev.target.closest?.('input, textarea, select, [contenteditable]')) return;
    const code = ev.code.replace(/^Numpad(\d)$/, 'Digit$1');
    if (GROUPS[code]) cycle(GROUPS[code]);
    else if (code in SOSA) link(anc[SOSA[code]])?.focus();
    else if (LINKS[code]) document.querySelector(`[accesskey="${LINKS[code]}"]`)?.click();
    else return;
    ev.preventDefault();
  });
})();
