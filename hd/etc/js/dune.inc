
(rule
  (package geneweb)
  (targets anomalies.js.gz anomalies.js.br)
  (deps (:input anomalies.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets autocomplete.js.gz autocomplete.js.br)
  (deps (:input autocomplete.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets autosize.min.js.gz autosize.min.js.br)
  (deps (:input autosize.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets bootstrap.bundle.min.js.gz bootstrap.bundle.min.js.br)
  (deps (:input bootstrap.bundle.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets chart.umd.min.js.gz chart.umd.min.js.br)
  (deps (:input chart.umd.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets checkdata.js.gz checkdata.js.br)
  (deps (:input checkdata.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets clearinput.js.gz clearinput.js.br)
  (deps (:input clearinput.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets communes_fr.js.gz communes_fr.js.br)
  (deps (:input communes_fr.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets cousins.js.gz cousins.js.br)
  (deps (:input cousins.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets dagSvg.js.gz dagSvg.js.br)
  (deps (:input dagSvg.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets datatables.bootstrap5.min.js.gz datatables.bootstrap5.min.js.br)
  (deps (:input datatables.bootstrap5.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets datatables.min.js.gz datatables.min.js.br)
  (deps (:input datatables.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets datatables.rowreorder.min.js.gz datatables.rowreorder.min.js.br)
  (deps (:input datatables.rowreorder.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets dropzone-min.js.gz dropzone-min.js.br)
  (deps (:input dropzone-min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets fanchart.js.gz fanchart.js.br)
  (deps (:input fanchart.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets html5sortable.min.js.gz html5sortable.min.js.br)
  (deps (:input html5sortable.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets jquery.min.js.gz jquery.min.js.br)
  (deps (:input jquery.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets lifelines.js.gz lifelines.js.br)
  (deps (:input lifelines.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets line.js.gz line.js.br)
  (deps (:input line.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets maphilight.js.gz maphilight.js.br)
  (deps (:input maphilight.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets media.js.gz media.js.br)
  (deps (:input media.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets notes_upd_gallery.js.gz notes_upd_gallery.js.br)
  (deps (:input notes_upd_gallery.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets p_mod.js.gz p_mod.js.br)
  (deps (:input p_mod.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets permalink.js.gz permalink.js.br)
  (deps (:input permalink.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets perso_keys.js.gz perso_keys.js.br)
  (deps (:input perso_keys.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets person_picker.js.gz person_picker.js.br)
  (deps (:input person_picker.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets placeFix.js.gz placeFix.js.br)
  (deps (:input placeFix.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets placeRef.js.gz placeRef.js.br)
  (deps (:input placeRef.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets place_input.js.gz place_input.js.br)
  (deps (:input place_input.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets places.js.gz places.js.br)
  (deps (:input places.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets relationmatrix.js.gz relationmatrix.js.br)
  (deps (:input relationmatrix.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets rlm_builder.js.gz rlm_builder.js.br)
  (deps (:input rlm_builder.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets tom-select.complete.min.js.gz tom-select.complete.min.js.br)
  (deps (:input tom-select.complete.min.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets upd_form.js.gz upd_form.js.br)
  (deps (:input upd_form.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets updateConflict.js.gz updateConflict.js.br)
  (deps (:input updateConflict.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets updateField.js.gz updateField.js.br)
  (deps (:input updateField.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets updateOrder.js.gz updateOrder.js.br)
  (deps (:input updateOrder.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))

(rule
  (package geneweb)
  (targets upddata.js.gz upddata.js.br)
  (deps (:input upddata.js))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))
