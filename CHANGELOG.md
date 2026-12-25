# Changelog

Notable changes to this project are recorded here.
The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

No packages have been released. Use development pins to a source commit
until the first release.

## [Unreleased]

### Added

- Component trees with distinct Actions, Effects, Events and Outputs, admission
  guards, synchronous deterministic scheduling, and message derivation through PPX.
- Routed service replies, request identities, timers, event readiness and portable
  blocking waits for application-owned driver loops.
- Automatic bug discovery through generated simulations, invariant checks,
  failure shrinking and exact reproduction, with transition harnesses,
  virtual time and simulation across multiple nodes.
- Structured observers, execution statistics, reporting pipelines and projections
  of ordered logs.
- Facts: a component made with `~reads` is told, for each Action, what its
  parent's slot computes from the parent's State (`Facts.bind`), and reads it
  with `Ctx.facts`. Observers are told too.
- `Port.to_child`: a lowerer or an Event adapter sends an Action straight to a
  child.
- Expressions as log field values in the PPX derivers, and `~fields` on a
  variant, for every constructor that has them.
- Runnable shop, wallet, P2P and projection examples, with tested guide snippets
  and traces shared across the three ports.

[Unreleased]: https://github.com/tizoc/causet.ml/commits/main/
