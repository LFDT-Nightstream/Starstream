# Ordinary tuple constructor binding guests

The four guests compare ordered values for annotated and repeated aliases, nested tag misses and Boolean misses.
The conditional helper emits before returning its tuple.
Its ordered values verify the selected helper executes once per use and the binding selects the correct fallback.

From the Starstream semantics workspace, set `STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE` and run
`"$KRS" kink compare --corpus interpret/kink/tuple-let-else-modes-guest/constructors --jobs 3`.
