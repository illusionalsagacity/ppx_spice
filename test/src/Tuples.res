@spice
type pair = (string, int)

@spice
type triple = (string, int, bool)

@spice
type nested = ((string, int), array<bool>)

@spice
type item = {
  id: int,
  name: string,
}

@spice
type withRecord = (int, item)

@spice
type recordWithTuple = {
  label: string,
  coords: (float, float),
}

@spice
type wide10 = (int, int, int, int, int, int, int, int, int, int)
