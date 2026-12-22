gwsetup starts, and stops when it cannot listen on the address asked for: no
computer has 192.0.2.1, reserved for documentation.

  $ gwsetup -bd . -lang en -i 192.0.2.1 > /dev/null
  Cannot bind any interface for 192.0.2.1:2316.
  [2]
