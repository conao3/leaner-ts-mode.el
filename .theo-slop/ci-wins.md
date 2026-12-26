# Execution time review

Both workflows call make check. Estimates below use local paired wall times in seconds, including fresh Emacs startup on both sides. They exclude queue time. Matrix totals sum runner seconds across four jobs. Parallel elapsed time will differ.

## 1. Reuse the pinned grammar

CI and release check fetch and compile leanflat on each run. With the same mode loaded and grammar availability checked, install versus already present took these times.

| Install | Reuse |
| ---: | ---: |
| 3.017690481 | 0.075957888 |
| 2.012156199 | 0.067839799 |
| 1.945348972 | 0.070208591 |

Median paired saving is 1.944316400 s per hit, or 7.777265600 s gross for four hits. This is an upper budget for cache overhead. Measure restore and save costs on Actions before adopting. Key the shared library by OS, architecture, tree-sitter ABI and pinned grammar revision. Validate loading and rebuild on failure. Keep release builds isolated from untrusted caches.

## 2. Register editing cases once

Makefile lines 32 and 37 both load the mode test file under check. Extract its grammar path setup and availability guard for the integration process. Keep all editing assertions in the unit run. The integration file defines its own server helpers.

In five pairs, both processes loaded Cort, the mode, the grammar guard and one passing control case. A additionally loaded the editing file. Cort reported 58 versus 1 cases. No server startup was timed.

| A | B |
| ---: | ---: |
| 0.127575982 | 0.089294432 |
| 0.147369177 | 0.074765362 |
| 0.105075449 | 0.089249042 |
| 0.110200678 | 0.084044218 |
| 0.129010327 | 0.076926287 |

Median paired saving is 0.038281550 s per check or 0.153126200 s per matrix. Low priority.

## Other checks

CI lacks concurrency cancellation and a job timeout. Consider per-PR cancellation and a timeout based on successful job durations. Neither saves time on a single healthy run. Release already serializes runs and sets 30/10/10 minute limits. Neither workflow uses --max-jobs 1. Make shares build and test-deps prerequisites within one invocation. Both disable Lean action caches and clone Keg afresh. No measured net saving claimed for those steps. No workflow edits here. A later workflow edit requires gh actions-lock per AGENTS.md.
