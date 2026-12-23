The places are followed by the number of the persons and families of each,
whatever its subplace for the places without it.

  $ gwc -bd . places.gw > /dev/null 2>&1
  $ cache_files -bd . -pl places > /dev/null
  $ lines () { gzip -dc etc/places/cache/places_$1.cache.gz | tr '\t' '|'; }
  $ lines places
  Angers|1
  Nantes|3
  $ lines subplaces
  [port] - Nantes|1
