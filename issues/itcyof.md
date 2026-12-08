Defects confirmed by the 2026-12-07 model audit: tests that pass without their guards

Requires: none

Verified by reading the source at 1f9778a, nothing run. Each fix wants a seeded defect shown failing first.

- [high] Tests/Main.lean:87-90 and 110-115: both tests still pass with `textFaults` or the missing-index guard removed
- Hooks.lean:65,85 and Index.lean:55: minor findings of the same audit; test cleanup

Approved by the owner 2026-12-08 (translated: "then let it have a queue", about this defect; and "I approve all", about the audit's items).
