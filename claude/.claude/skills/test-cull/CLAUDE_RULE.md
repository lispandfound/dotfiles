## Writing tests

- **Refactor-survival litmus:** a test must keep passing when private helpers are
  inlined, split or renamed, internal data structures or algorithms change, or
  internal call order and counts change, as long as the public contract holds.
- Test public contracts: exported API, CLI, file and wire formats, return and
  error types, documented pre/postconditions.
- Test real boundaries: empty/zero/null, domain limits, malformed input, failure
  across module boundaries.
- When several examples check one general law, write a property instead
  (`hypothesis`, `proptest`, or the project's PBT library): round-trip, invariant,
  idempotence, metamorphic, or a differential check against a simple reference.
- Property hygiene: never restate the implementation in the assertion; build
  valid inputs in the strategy rather than filtering most of them away.
- Keep one named example for each real bug a property covers.
- Fake only true external I/O (network, filesystem, clock, DB). No
  `assert_called_with` / `toHaveBeenCalledWith` on internal modules.
- Do not import `_private` symbols or assert internal attributes; do not echo
  the implementation's formula; do not add parametrised cases from an
  equivalence class already covered; do not snapshot internal objects or
  formatting that is not a contract.
- Run `/test-cull` on new tests before finishing.
