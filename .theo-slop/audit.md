# Stage 1 audit

17 findings at `9796e26bea789462e031d2ab004f14ce895567b1`. The 125 Cort checks passed in each of ten processes. Median wall time was 2.727870 s. See `baseline.json` for the runtime configuration.

Stage 1 candidates require independent verification. No complete test is classified as incapable of failure.

No code-restating comments warrant a finding. The sentinel and recursive-read comments explain ordering constraints.

Child process lifetimes and staged event delivery are excluded. The fixed wait finding concerns the parent only.

The API inventory covers loaded public definitions, features, generated accessors, copiers, mode support variables, faces and groups. A double hyphen marks private names. Nil in the argument column denotes no parameters.

## Review scope

`.dir-locals.el`, `bb-agent-compose.el`, `bb-agent-core.el`, `bb-agent-list.el`, `bb-agent-thread.el`, `bb-agent-timeline.el`, `bb-agent.el`, `test/bb-agent-tests.el`, `test/fake-bb`, `test/fake-bb-events`, `Keg`, `Makefile`, `flake.nix`

## F01  Weak assertion

`test/bb-agent-tests.el:367`

The last thread-follows-events check calls the composer factory. It creates the missing buffer itself, so removal of composer setup still satisfies this field. The other fields can fail.

Suppress compose-show and inspect compose--find before calling the factory.

## F02  Equivalent inputs

`test/bb-agent-tests.el:497-499`

The second unread-line assertion compares a nil cutoff with the default nil cutoff. Both renders create fresh buffers, so a deterministic renderer that always inserts NEW passes this comparison.

Force an unconditional marker and compare the result with a literal no-marker expectation.

## F03  Fixture isolation

`test/bb-agent-tests.el:317-318`

Fake command teardown deletes every Emacs process, including processes started outside the fixture.

In a disposable batch Emacs start a separate pipe process before the fixture and check its liveness afterwards.

## F04  Fixed wait

`test/bb-agent-tests.el:1276-1283`

The parent polls with an external 50 ms sleep to defer sentinel dispatch. After restarting it always pumps five 50 ms windows, up to 250 ms even when the old sentinel already ran.

Preserve deferred dispatch before restart. Track completion of the old sentinel and stop pumping once observed, with a deadline.

## F05  Sorting bug

`bb-agent-list.el:151-160,870-884`

Choosing title from updated reports ascending but sorts A and B as B then A in Emacs 31.1. The title comparator inverts the descending flag.

Check both directions against the displayed direction after choosing title twice.

## F06  Cache miss

`bb-agent-core.el:345-349`

An empty JSON array parses to nil. The cache treats a stored nil as absent. Two project lookups with a resolved nil result invoked the runner twice. Section grouping also looks up sections per row.

Count calls for two empty results, clear the cache and verify that the next lookup fetches again.

## F07  Decision handling

`bb-agent-timeline.el:909-927`

Parsing an approval with an explicit empty availableDecisions array yields nil. The fallback then offers Allow once, Allow for session and Deny. This demonstrates local button behavior only.

Confirm the protocol meaning of an empty array and compare missing, empty and restricted decision lists.

## F08  Diff count bug

`bb-agent-timeline.el:371-380`

The counter skips all lines beginning with three plus or minus signs. A one-line hunk replacing --old with ++new produced (0 . 0) instead of (1 . 1).

Check a unified diff with file headers, a hunk header and those two content lines.

## F09  Fold boundary

`bb-agent-timeline.el:776-784`

A trimmed 13-line message contains 12 newlines. The default limit is 12 lines, but the strict newline comparison leaves this message open.

Render 12, 13 and 14 nonblank lines with the default option and inspect the initial fold.

## F10  Redundant wrapper

`bb-agent-core.el:252-254,269`

The private two-string comparator duplicates Emacs version< by parsing both versions and calling version-list-<.

Compare results for 0.2.9, 0.3.0 and 0.3.0.1 against the minimum version.

## F11  Duplicate branch

`bb-agent-timeline.el:1048-1056`

The singleton and fallback branches of close-step return identical work segments. The renderer already handles singleton segments.

Compare empty, reasoning-only, one-command and mixed segments.

## F12  Unreachable rendering

`bb-agent-timeline.el:314-317,631-634,685,688-690,1238-1256`

Interactions and warnings are outside work-kinds. Normal segment dispatch sends them to the interaction and line renderers, bypassing the corresponding work title, body and fold exceptions.

Trace insert-work for pending questions and provider warnings in flat and collapsed turns.

## F13  Unused face

`bb-agent-timeline.el:77`

The public bb-agent-turn face has no in-tree rendering reference. The turn case in insert-line emits no text. External customization remains possible.

Check external users before considering any public API change.

## F14  Duplicate scan

`bb-agent-timeline.el:1033-1034`

Group face and title independently scan the same items with the same running predicate. A finished group traverses every item twice.

Count predicate calls for a completed group and compare face and text for live groups.

## F15  Duplicate request

`bb-agent-thread.el:650,1182-1202`

A fresh thread starts metadata refresh and independently requests the same thread show JSON for unread placement. Both read the same ID.

Count show calls on first open with reconnect disabled. Preserve read timing, search positioning and reopening behavior.

## F16  Duplicate action

`bb-agent-compose.el:533-538 and bb-agent-thread.el:942-946`

The composer and thread commands issue the same stop command and success message. Their ID guards differ.

Compare both commands with a loaded thread and preserve the new composer no-op.

## F17  Repeated lookup

`bb-agent-list.el:182-200`

Both parent checks use linear membership on the complete ID list. The full redraw measurement in 10wh.md isolates this choice.

Compare order, depth, missing parents and rendered properties with an equal hash table.
