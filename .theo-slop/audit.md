# Stage 1 audit

At b3f4bc0797626cf9d3fa7799d58c634cee686a1b, five fresh-process repetitions passed all 148 Cort and 10 ERT cases each. No observed flakes across 790 executions. See baseline.json for timings and dependency revisions. The editing subset is counted once. The VM lacked Nix, Keg and Lake. Direct source runs used Debian Emacs 30.1 with tree-sitter 0.26.11 because the stock 0.22 runtime rejected grammar ABI 15. Lint, compilation and live server integration remain unverified.

| ID | Evidence for independent review |
| --- | --- |
| S1 | An empty LEAN_PATH component aborts indexing and silently disables module completion. |
| S2 | A custom Lake source directory splits the import name and readable file across two entries. |
| T1 | The cache test checks scan counts but accepts discarded results. |
| T2 | The missing Lake case can pass without reaching the simulated failure. |

See audit.json for probes and suggested checks. Both tests retain useful coverage. Strengthen them in place. The repeated execution of 57 cases belongs to CI accounting only. No confirmed unused private definition or independently removable duplicate test surfaced. The two 50 ms accept-process-output loops service asynchronous events with deadlines. No unnecessary fixed sleep identified. No victim process change proposed.

The API inventory covers explicit public definitions and method signatures across all eleven libraries. The measured completion candidate is scoped to annotation lookup. No source, tests or workflows changed.
