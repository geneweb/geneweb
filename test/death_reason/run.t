A death reason without a date (k0: killed, s0: disappeared) is kept by gwc
and written back by gwu.

  $ gwc -bd . -o a death.gw > /dev/null 2>&1
  $ gwu -bd . a -o a.gw > /dev/null 2>&1
  $ grep -oE '(John|Jane) 18[0-9]{2} [ks]0' a.gw
  John 1800 k0
  Jane 1802 s0
