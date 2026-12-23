
(rule
  (package geneweb)
  (targets communes-fr.tsv.gz communes-fr.tsv.br)
  (deps (:input communes-fr.tsv))
  (action
    (concurrent
      (run gzip -9 -k -f %{input})
      (run brotli -q 11 %{input}))))
