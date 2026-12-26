# Stage 2 independent disproof

Reviewed `52448358c5e750ee0145206a258ae040e5aa5d43` against the Stage 1 inventory.

**12 survived, 4 disproved, 1 vetoed.** A disproved recommendation can describe real behavior if the proposed change lacks evidence of a defect or qualifying benefit.

Emacs 31.1 batch source load with baseline.json dependency revisions. All 125 Cort checks passed. All 183 inventory entries resolved. Nix unavailable, so no Keg build or lint.

Keep all public definitions, signatures and downstream behavior. Preserve every child sleep, including the 60 s stream victims and 0.5 s staged delivery. F04 covers only parent pumping after restart.

## F01 survived | Composer check creates its own evidence

`test/bb-agent-tests.el:367`

With bb-agent-compose-show suppressed, the full thread-follows-events tuple still matched. The composer was absent immediately before the final lookup. bb-agent-compose--buffer creates it on a miss (bb-agent-compose.el:586-604). Use the read-only --find check for that field. The other four fields remain meaningful.

## F02 survived | Nil cutoff comparison cannot detect an extra marker

`test/bb-agent-tests.el:497-499`

Forcing --unread-index to return zero inserted NEW at offset 3 in both strings and the comparison passed. Both renders use fresh buffers and the cutoff defaults to nil. The literal snapshot at test line 120 already catches this mutation. Only the redundant comparison survives, with no claim of a suite-wide coverage gap.

## F03 survived | Fixture destroys unrelated processes

`test/bb-agent-tests.el:317-318`

A live make-pipe-process created before an empty --with-fake body was dead afterwards. The outer unwind-protect deletes the entire process-list even after --call has stopped the event stream. Restrict cleanup to fixture-owned processes and preserve existing sessions.

## F04 survived | Parent waits after sentinel completion

`test/bb-agent-tests.el:1276-1283`

In three paired restart probes the old process had exited without dispatch before restart. Waiting for its bb-agent-exited property (bb-agent-core.el:194-209) took one pump each time, 50.2-50.4 ms versus 259.4-259.8 ms for five pumps. All six observed the old sentinel and a distinct current process in connecting state. Bound the wait and assert completion. Preserve the pre-restart call-process barrier, the replacement sleep 60 and all other child lifetimes.

## F05 survived | Title sort reverses its announced order

`bb-agent-list.el:151-160,870-884`

Starting from updated, two choose-sort calls announced ascending then descending. The corresponding --sorted results were B,A then A,B. The title key already uses downcase and string<. Only title negates the direction passed to :reverse. Check both toggles and preserve newest-first date sorting.

## F06 survived | Successful empty lists miss the cache

`bb-agent-core.el:345-349`

A counted runner resolving parsed [] was called twice for two --projects reads and three times after clearing and reading again. The or form misses a stored nil. --known calls fetch on redraw and --group-of requests sections for each section ID (bb-agent-list.el:162-180,256-270,299-326). Distinguish absence from successful nil while retaining explicit invalidation, missing-ID retries, error propagation and cache-peek behavior.

## F07 disproved | Empty decision semantics unproven

`bb-agent-timeline.el:909-927`

Missing and empty availableDecisions both produced three ordinary approval choices. A deny-only list produced only Deny. Card rendering, response selection and submission validation share --interaction-actions (bb-agent-thread.el:801,917-921). The fixture at test line 91 supplies explicit choices. No contract in this checkout says [] forbids the fallback. Changing compatibility behavior would require protocol evidence.

## F08 survived | Diff content mistaken for file headers

`bb-agent-timeline.el:371-380`

With file headers and @@ -1 +1 @@, replacing old with new returned (1 . 1). Replacing --old with ++new returned (0 . 0) because the hunk records start with --- and +++. --work-title displays these counts for each file at line 611. Distinguish hunk content from headers, including content beginning with spaces after the signs.

## F09 survived | First over-limit message stays open

`bb-agent-timeline.el:776-784`

Fresh renders of 12, 13 and 14 nonblank lines showed the body, showed it again, then hid it. The public option at line 86 promises folding above 12 lines. Trimming leaves only 12 separators for 13 lines. Preserve explicit user fold overrides.

## F10 survived | Exact private copy of version<

`bb-agent-core.el:252-254,269`

Emacs 31.1 lisp/subr.el defines version< with the same version-list-< call on two version-to-list results. Both returned t, nil, nil for 0.2.9, 0.3.0 and 0.3.0.1 against 0.3.0. The sole caller already validates dotted numeric strings. Only the private duplicate is redundant. Keep bb-agent-check-events-version and its validation and diagnostics.

## F11 survived | Identical singleton branch

`bb-agent-timeline.el:1048-1056`

Empty, reasoning-only, command-only and mixed runs yielded no segment, single, work and work respectively. The last two cond arms construct exactly the same list. --insert-segments at lines 1258-1267 handles cardinality separately. Only the redundant conditional arm is removable.

## F12 survived | Unreachable work renderer cases

`bb-agent-timeline.el:314-317,631-634,685,688-690,1238-1256`

--segments admits only --work-kinds into runs. Interactions and warnings are excluded. An error trap on --insert-work never fired for a pending question and warning rendered both flat and inside a reopened completed turn. Both showed Answer and the warning. The fold recurses through --segments at line 1233. Only the interaction and warning work-title cases, warning work-body case and interaction exclusion in --has-body-p are dead. Preserve the live card, warning line and suppression paths.

## F13 vetoed | Public face must remain

`bb-agent-timeline.el:77`

The only package occurrence is the defface and the turn line emits no title. Nevertheless facep succeeds and the inventory explicitly exports bb-agent-turn. Themes and user customizations can name it independently of any in-tree renderer. Veto removal or renaming.

## F14 disproved | Two scans lack a measured redraw benefit

`bb-agent-timeline.el:1033-1034`

A closed two-item completed group made four running checks and showed Ran 1 command with bb-agent-work. With the first item running there were two checks and Running 1 command with bb-agent-running. Both results are used. Predicate counts alone establish no 1.5x rendering gain.

## F15 disproved | Two requests serve different lifecycles

`bb-agent-thread.el:650,1182-1202`

The fresh fake thread issued two identical show calls. --refresh-now supplies header metadata and tracks attention before settings, queue and context. The per-open request also runs on reuse, controls read timing and respects search suppression (bb-agent-thread.el:91-95,685-699,1196-1219). Failures can resolve independently. No incorrect outcome or qualifying speedup was demonstrated for merging them.

## F16 disproved | Separate public stop commands

`bb-agent-compose.el:533-538 and bb-agent-thread.el:942-946`

With ID a, both commands issued thread stop a and share success text. Without an ID the composer did nothing and the thread command signaled user-error. Both have mode bindings and the thread button calls the thread command. Extracting one shared action adds indirection without fixing a defect. Preserve both commands and guards.

## F17 survived | Parent index clears threshold under stress

`bb-agent-list.el:182-200`

Full redraw with 5,000 rows improved by 1.955x across alternating trials. The slowest ratio was 1.787x. At 100 rows the geometric mean was only 1.034x. Limit the finding to large lists with late parents. Use equal membership within each supplied subgroup and preserve both traversal passes, sibling order, depth and missing-parent roots. The list fetch at lines 343-346 has no explicit client limit. The search limit is separate.

## F17 independent redraw measurements

Follow 10wh.md with one discarded BA warm-up per size. Alternate AB and BA for ten pairs, starting AB. A uses the original function and B builds an equal ID table before grouping. Use 90% children and 10% late parents at each size. Include GC during redraw. Compare nesting with equal and each rendered pair with equal-including-properties. All matched, including a separate child-first case with siblings, a grandchild and an absent parent.

Geometric mean of A/B with the approximate lower endpoint of the paired 95% log-t interval as in 10wh.md. One batch process, synthetic inputs, no network timing. Raw paired seconds are in `disproof.json`.

| Rows | Geometric mean | Lower endpoint |
| ---: | ---: | ---: |
| 100 | 1.034x | 0.810x |
| 5000 | 1.955x | 1.878x |

## CI review

No CI lead qualifies. ci.yml runs make check once on each of 31.1 and snapshot. Superseded PR cancellation needs overlapping runs and the projected 5.456 seconds uses local medians. Timeout and cache savings are unmeasured. Keep both targets and the separate release jobs. No workflow or lock changes.
