# RJSON conventions (encode hot path)

## Cost model (measured, SBCL 2.6.8)

Encoding N xref-able objects is O(N) time: `register-xref-object`
looks the object up by identity in the session's EQ table and appends
one `history-entry` struct to the tag vector. The old linear `find`
over the vector was O(N^2) (70.7 ms/op at N=2000 shared objects, now
4.0 ms/op; allocation within a few percent, transient per session).

Serializer allocation (same setup, `get-bytes-consed` per encode):
`fast-encode-*` take one subform list, never `&rest` — `APPLY` into
`&rest` copied the argument list on every node (sprof:
`listify_rest_arg`, ~20-25% of encode allocation). `fast-encode-xref`
emits `rjconstruct`/`rjref` calls directly instead of building and
re-encoding the lists. Hash N=2000: 410 -> 282 KB/enc (-31%);
vector N=2000: 287 -> 256 KB/enc (-11%); shared500: 106 -> 73 KB
(-31%). Encode-side remainder is the IR itself (one list per
array/object node) plus the output; `with-output-to-string` buffer
growth dominates string-sink numbers (a sink artifact — sockets do
not pay it). Output bytes are golden-locked in test/all-tests.lisp.

## Session protocol

- `encoding-session` carries two parallel indexes: `history`
  (object -> entry, EQ) for registration, `history-vector`
  (reftag -> entry) for serialization. Tags are vector positions,
  assigned in first-seen order; both indexes publish a new entry
  *before* its representation is computed, so cyclic objects resolve
  to their own in-progress entry.
- `history-entry` is a struct with the historical accessor names
  (`entry-object`, `entry-paren-form`, `entry-refcount`,
  `entry-reftag`, `entry-type`); construct with `%make-history-entry`.
  `entry-type` caches `rjson-type` of the object, computed once at
  registration — the serializer used to re-run that CLOS dispatch
  for every node that referenced the object.
- `*rjson-forms*` stays the single dispatch table for `fast-encode`
  operators (it is user-extensible: new operators work without
  touching the encoder).

## Generic-function protocol (unchanged)

`represent-rjson` / `represent-rjson-slot` / `represented-slots` /
`rjson-type` / `rjson-type-of-class` / `rjson-allocation-arguments` /
`xref-p`. Custom `represent-rjson` methods must call `represent`
(not `represent-rjson`) on referenced objects so cross-references
register. `rjson-type` must be a pure function of the object: it is
called once per xref-able object per encode and cached on the
history entry (see above), so it must not mutate or depend on
encode progress.

## Macro policy

The macro set is intentionally empty: the protocol above is
generic functions plus data (`*rjson-forms*`, IR lists), which covers
every extension point. Same bar as elsewhere: three use sites
minimum, closure-allocation justification, and an inspected expansion
before a macro earns its place.
