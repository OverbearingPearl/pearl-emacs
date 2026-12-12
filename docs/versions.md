# Versions

`0.1.0` is the first release, and the shape is meant to hold. A `0.1.x`
release adds; it does not change what is already here.

`Command` is the vocabulary and grows every time an editor learns a verb. It is
`#[non_exhaustive]`, so a host writes one `_` arm once and a new verb arrives
without a new release of the host.

A change that cannot be an addition is `0.2.0`, and its notes say the one line
a host edits.
