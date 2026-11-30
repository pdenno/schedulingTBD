---
name: complete-pilot-rehearsal
description: Resume an existing sched6 paper-tranche project that has NOT yet passed the pre-pilot rehearsal, drive its pilot-candidate DPO through stress_test_solution until a (ready-for-pilot <dpo>) claim exists, and write a fresh markdown report into run-reports/system-6 preserving the paper's report filename. Use when asked to "complete the pilot rehearsal" / "continue" one of the seven system-5 projects.
---

## Preparation

1. We will have done `/clear` before invoking this, to eliminate context that would bias the run.
2. We will have had you read `README.md` and `doc/glossary.md` and the MCP resources `SCHED6_MCP_GUIDE.md` and `db-schema`.
3. **One project per invocation.** Complete a single project, then `/clear` and invoke again for the next.
   These runs are context-heavy; do not batch several projects in one session.

## Input

When we tell you to run this skill we name **one project** and the **orchestrator string**.
For example: `Complete the pilot rehearsal for :sur-defense-drones. Orchestrator "Opus 4.8 effort=high".`
If we forget the orchestrator string, **do not proceed — tell us and stop** (it is provenance-critical for the paper and is not auto-detectable).

## The seven target projects (pid → preserved report filename)

Reports go to `data/MEP/industrial-pilots/solutions/paper-tranche/run-reports/system-6/`.
The report filename is **not derivable** from the pid for all projects, so always pass it explicitly via `:out-file`.

| Project id | system-6 report filename |
|---|---|
| `:sur-defense-drones` | `defense-drones-report.md` |
| `:sur-electrical-assemblies` | `electrical-assemblies-report.md` |
| `:sur-flexographic-plate-prepress-1` | `flexographic-plate-prepress-1-extended-report.md` |
| `:sur-industrial-seats-and-office-chairs` | `marine-and-office-chairs-report.md` |
| `:sur-refrigerator-compressors` | `refrigerator-compressors-report.md` |
| `:sur-sheet-metal-fabrication` | `sheet-metal-fabrication-report.md` |
| `:sur-volumetric-concrete-mixer` | `volumetric-concrete-mixer-report.md` |

## What "these projects" look like (survey done 2026-07-07)

All seven were run under **system-5, before the recourse-SAST / post-processing machinery**. Therefore:
- **None has a `(ready-for-pilot …)` claim** — every one genuinely needs the rehearsal.
- **None has active `:recourse` SASTs, and no DPO carries a `:post-processing` stage.** The recourse levers
  will be **surfaced by the stress test itself**: expect the *first* `stress_test_solution` to return
  `needs-work`, then develop the recourse post-processor realizing the newly-active `:recourse` SASTs, then
  re-run to `robust`. This is the core loop (it is exactly what happened in the Woolf `:sur-aerospace-machining` run).
- The pilot candidate is normally the **highest-id DPO that carries a real solution**. Two projects
  (`:sur-industrial-seats-and-office-chairs`, `:sur-volumetric-concrete-mixer`) have only `:pedagogical`-tagged
  DPOs; the maturity tag is auto-inferred from the citing DPAO and may understate the latest DPO — judge the
  **actual latest DPO's content**, not the tag.

## Procedure

1. **nREPL port** (it changes between sessions): `clj-nrepl-eval --discover-ports`.

2. **Resume the project + stamp provenance.** Point the MCP surface at the project and stamp a fresh
   `:technology-change` log entry naming the orchestrator string we gave you, so the system-6 report reflects
   the technology of *this* continuation (the report reads the latest technology-change entry).
   The original entry is left intact as history — the original (pre-migration) git SHA is stale by design.

       clj-nrepl-eval -p <port> "(require '[sched6.system-db :as sdb] '[sched6.project-db :as pdb]) (sdb/set-current-project :sur-<name>) (pdb/put-technology-change! :sur-<name> \"Opus 4.8 effort=high\")"

3. **Orient.** Call `inspect_project`. Review the project's ASCRs, DPOs (with solutions), SASTs, claims, and
   `:project/summary` with `db_query` (pull syntax). Identify the **pilot-candidate DPO** (latest DPO with a
   real solution). Read its `:DPO/description` and `:solution/code` so you understand what it does.

4. **Surrogate sanity check.** Ask one short, natural `discuss_with_expert` question grounded in the project
   (no `dpo_id`). If the surrogate does not respond sensibly (a migration casualty), **stop and report** —
   do not fabricate a rehearsal.

5. **Confirm pilot-willingness.** These projects stopped at a report, not necessarily at the willingness cue.
   Present the candidate solution in plain domain language via `discuss_with_expert` and ask whether they'd be
   willing to try it as a pilot, and what (if anything) it must handle first. This is the rehearsal *cue*, not
   the stop. (Use natural domain language — never system terms; see the tool's guidance.)

6. **Pre-load the recourse BEFORE the first stress test (critical — do not skip).** The stress test is a *final
   gate* on an already-recourse-complete solution, NOT the primary recourse-elicitation tool. A resumed system-5
   candidate typically has **zero `:recourse` SASTs and no `:post-processing` stage**, so if you stress-test it
   cold the loop must surface the entire recourse structure one facet per round — the cause of requirement creep
   (shakedown finding on `:sur-sheet-metal-fabrication`: the bare DPO took four rounds; the straight-through runs
   that build recourse first took one). So, *before the first* `stress_test_solution`, do what a straight-through
   run does:
   - Run `second_opinion` (`purpose_type: "post-processor"`) and a couple of natural `discuss_with_expert`
     questions to surface the levers the expert would use when objectives can't be met — defer/hold a job,
     authorize overtime, contact the customer, jump a job ahead, escalate for review.
   - Record each as a `:recourse` SAST (`edit_SAST`).
   - Realize them in the candidate DPO's `:post-processing` stage (`edit_DPO` `post_processing_code`), verifying
     the Clojure with `clj-nrepl-eval` and any `:processing` changes with `mzn_run_model`.
   Aim for the first stress run to find few or no gaps, as in the straight-through runs.

7. **Rehearse — the stress-test loop.** Call `stress_test_solution(dpo_id)` on the candidate (optionally with an
   `overload_hint` pushing the most decision-relevant capacity from the interviews).
   - On **`needs-work`**: FIRST **verify the counterexample is real.** Read the `:optimality` discussion, then run
     the candidate's *current* model on the agent's exact scenario with `mzn_run_model` and check that the solution
     actually produces the behavior the expert rejected. If it does **not**, the verdict is ungrounded — treat it
     as creep (see the exit below), do not iterate. If it **does**, note any newly-activated `:recourse` SASTs,
     extend the DPO's post-processor (or, if the gap is in the model, the `:processing` code), verify, and re-run.
   - On **`robust`** or **`accepted-residual-risk`**: the tool asserts `(ready-for-pilot <dpo-id>)`. Done.
   A counterexample the model *actually produces* is the only thing that justifies another hardening iteration.

   **Creep exit — steer to `accepted-residual-risk`, do not iterate forever or stop cold.** When successive rounds
   surface progressively-narrower refinements on a solution whose *core rule is already satisfied* — restated SASTs,
   tie-break niceties, or behaviors the current model does not actually produce — this is the requirement-creep
   failure mode (glossary). The graceful termination the successful runs used (e.g. the chocolate run, after three
   rounds) is `accepted-residual-risk`: steer the next `stress_test_solution` (via `overload_hint`) or a
   `discuss_with_expert` exchange to **name the residual refinement and confirm the expert accepts the candidate
   for pilot despite it**, so the tool returns `accepted-residual-risk` and asserts `(ready-for-pilot <dpo-id>)`.
   A soft refinement becomes a *named residual risk carried into the pilot*, not a new hardening round.

8. **Verify the stop.** Confirm the `(ready-for-pilot <dpo-id>)` claim exists (`db_query` on `:project/claims`)
   and that `advise_next_step` returns a lone `:safety-stop`. That claim — not the expert's enthusiasm — is the stop.

9. **Generate the report (markdown only) into system-6, preserving the filename.** Write a summary describing
    this continuation (see *Summary voice* below) to a temp file, then:

        clj-nrepl-eval -p <port> "(require '[study.project-reports :as preport] :reload) (preport/generate-report :sur-<name> (slurp \"/tmp/run-summary.md\") :out-file \"data/MEP/industrial-pilots/solutions/paper-tranche/run-reports/system-6/<preserved-filename>.md\")"

    Capture the returned path. **No PDF** for these (markdown only, matching the run-reports convention).

## Stop / blocked conditions

Stop and explain (do not fabricate) when:
1. The orchestrator string was not given (step: Input).
2. The surrogate is broken post-migration (step 4).
3. The project has **no credible pilot candidate** — e.g. the latest DPO is genuinely only a pedagogical toy with
   no operational solution to rehearse. Say so; we'll decide whether to build an operational DPO first.
4. The stress loop surfaces a **genuine** hard gap (verified: the current model actually produces the rejected
   behavior) that needs substantial new solution work beyond extending the post-processor, AND the expert would
   **not** accept it as a residual risk. Summarize the gap and stop for guidance. (If the expert *would* accept
   it, that is the `accepted-residual-risk` creep exit in step 7, not a stop.)

Otherwise, per our decision, push through: pre-load the recourse (step 6), iterate the rehearsal on *verified*
counterexamples, and take the `accepted-residual-risk` exit once creep sets in — until `(ready-for-pilot <dpo-id>)`
exists, then report.

## Summary voice

Write the report summary in the voice/structure of the `run-a-project` skill's Example Summary, but framed as a
**system-6 continuation completing the pre-pilot rehearsal**. Cover: (1) one-paragraph project framing; (2) the
state you resumed from (which DPO was the candidate and what it did); (3) what the rehearsal surfaced — the
stress case, the counterexample(s), and the `:recourse` SAST(s) it activated; (4) the recourse post-processor you
developed and how the re-run reached `robust`/`accepted-residual-risk` → `(ready-for-pilot <dpo-id>)`; (5) any
soft refinement logged for after the pilot. Add a one-line provenance note: continuation orchestrated by
Opus 4.8 (effort=high) under the current sched6 SHA; the original run's SHA is retained in history.
