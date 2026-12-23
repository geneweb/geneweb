/**
 * place_input.js — place fields of the update forms (place_input macro of
 * upd_utils.txt). A place field holds the place as stored, "[subplace] -
 * place", or typed "subplace|place"; the server composes it with its
 * subplace field (Place.of_input), whose data-place is the id of the place
 * field. Below them, the place recorded is shown while it differs from the
 * place field, above the suggestions. autocomplete.js completes the place
 * of the place field, and in the subplace field the places with a subplace
 * of the place typed, all of them from the focus on.
 */
;(function () {
  'use strict';

  // "[subplace] - ", with a hyphen, an en dash or an em dash (Dict.suburb)
  const SUBPLACE = /^\[[^\]]*\] *[-–—] *(?=\S)/;

  /** Offset of the place in a value, after its subplace. */
  const placeStart = v => {
    const m = SUBPLACE.exec(v);
    return m ? m[0].length : v.indexOf('|') + 1;
  };

  /** The place recorded from a place and a subplace (Place.of_input). */
  const recorded = (place, sub) => {
    const compose = (s, p) => {
      s = s.replace(/[[\]]/g, '').trim();
      p = p.trim();
      return !s ? p : !p ? s : `[${s}] - ${p}`;
    };
    place = place.trim();
    sub = sub.trim();
    if (SUBPLACE.test(place)) return sub ? compose(sub, place.slice(placeStart(place))) : place;
    const i = place.indexOf('|');
    return i < 0 ? compose(sub, place) : compose(sub || place.slice(0, i), place.slice(i + 1));
  };

  const placeOf = sub => document.getElementById(sub.dataset.place);

  /** The dropdown opens under the place recorded, when shown. */
  const below = input => {
    const view = document.getElementById((input.dataset.place || input.id) + '_view');
    return view && !view.hidden ? view : input;
  };

  document.addEventListener('input', e => {
    const t = e.target;
    const sub = 'place' in t.dataset ? t : t.id && document.getElementById(t.id + '_sub');
    const place = sub && placeOf(sub);
    const view = place && document.getElementById(place.id + '_view');
    if (!view) return;
    const value = recorded(place.value, sub.value);
    view.textContent = '→ ' + value;
    view.hidden = value === place.value.trim();
  });

  window.AC_ADAPTERS = Object.assign(window.AC_ADAPTERS || {}, {
    datalist_places: {
      below,
      autocomplete: 'off',
      term: input => input.value.slice(placeStart(input.value)),
      pick: (input, value) => {
        input.value = input.value.slice(0, placeStart(input.value)) + value;
      }
    },
    datalist_subplaces: {
      below,
      autocomplete: 'off',
      context: input => {
        const place = placeOf(input);
        return place ? place.value.slice(placeStart(place.value)) : '';
      },
      pick: (input, value) => {
        const m = SUBPLACE.exec(value);
        if (!m) {
          input.value = value;
          return;
        }
        input.value = value.slice(1, value.indexOf(']')).trim();
        const place = placeOf(input);
        if (place && !place.value.slice(placeStart(place.value)).trim()) {
          place.value = value.slice(m[0].length);
        }
      }
    }
  });
})();
