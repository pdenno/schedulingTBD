---
name: assess-project
description: Apply the Sched6 AF-6 (ANALYSIS_FRAMEWORK_6) system-verification methodology to a completed Sched6 project run — score questions Q1–Q7 GREEN/YELLOW/RED with findings, record the result in the study DB, and write a `docs/Reviews/<project>-analysis.md` report. Use when asked to assess, verify, or AF-6-analyze a Sched6 project run (e.g. "assess :sur-electrical-assemblies").
---

# Assess a Sched6 project run (AF-6)

You apply the AF-6 framework yourself (frontier judgment), then persist the structured result to the
study DB via the REPL. This is the **interactive** counterpart of the headless Clojure function
`study.study-db/assess-project!`, which uses a gpt-5.4 agent. Both write the same `:assessment`
shape, so don't run both on the same run unless you want two records (a useful A-vs-B comparison).

## Input
A project id — a pid keyword such as `:sur-electrical-assemblies`. Take it from the user's request.
If none is given, discover the port (step 1) and list registered projects with
`clj-nrepl-eval -p <port> "(sched6.sutil/db-ids)"`, then ask which to assess.

## Procedure

1. **nREPL port** (it changes between sessions): `clj-nrepl-eval --discover-ports`.

2. **Generate + read the report** — the self-contained AF-6 input:
   `clj-nrepl-eval -p <port> "(study.project-reports/generate-report :<pid> (or (sched6.project-db/get-project-summary :<pid>) \"(AF-6)\"))"`
   It returns the report path. Read that file in full — including the **`## SAST Evolution`** section, which is the deterministic input for Q1 (and evidence for Q3/Q5).

3. **Read the methodology** (do not skip — it changes; you are on v6):
   - `docs/Reviews/ANALYSIS_FRAMEWORK_6.md` — the questions and recommended order (Q4 → Q5 → Q3 → Q1 → Q6 → Q7 → Q2). See its "Changes from AF-5" table for the renumbering.
   - `docs/Reviews/analysis-report-form.md` — the shape and voice of each question's findings.
   - `docs/Reviews/refrigerator-compressors-analysis.md` — a reference output (written under **AF-5 numbering**; map Q4a→Q4, Q4b→Q5, Q5→Q6, Q6→Q7). **Reach independent conclusions; do not anchor on its scores.**
   For evidence you may also query the project DB directly via the sched6 `db_query` MCP tool.

4. **Assess.** For each of Q1, Q2, Q3, Q4, Q5, Q6, Q7 assign GREEN / YELLOW / RED and write
   concise findings citing specifics (Q&A ids, DPO numbers, SAST ids/slots, ASCRs). For Q1, judge
   `:processing` SASTs against the MiniZinc and `:post-processing` SASTs against the post-processing
   stage (composite solutions). Then a headline ("N GREEN, N YELLOW, N RED") and a 2–4 sentence summary.

5. **Record in the study DB.** To avoid shell-quoting prose, Write the result to `/tmp/af6-<pid>.edn`
   as EDN of this shape:
   ```clojure
   {:framework :AF-6
	:summary "Headline: <n> GREEN, <n> YELLOW, <n> RED. <2-4 sentence summary>"
	:findings [{:question :Q1  :score :GREEN  :text "..."}
			   {:question :Q2  :score :YELLOW :text "..."}
			   {:question :Q3  :score :RED    :text "..."}
			   {:question :Q4  :score :GREEN  :text "..."}
			   {:question :Q5  :score :YELLOW :text "..."}
			   {:question :Q6  :score :GREEN  :text "..."}
			   {:question :Q7  :score :GREEN  :text "..."}]}
   ```
   Then ingest (include `:partner`/`:manufacturer` when known — MEP id from `study.mep`, e.g.
   `:texas` = TMAC):
   ```
   clj-nrepl-eval -p <port> "(study.study-db/add-af-assessment! :<pid> (clojure.edn/read-string (slurp \"/tmp/af6-<pid>.edn\")) :partner {:partner/id :<mep> :partner/name \"<name>\" :partner/MEP :<mep>})"
   ```

6. **Write the analysis report** (`.md`, alongside the DB record — same EDN, human-readable):
   ```
   clj-nrepl-eval -p <port> "(study.study-db/write-analysis-report! :<pid> (clojure.edn/read-string (slurp \"/tmp/af6-<pid>.edn\")) :producer :<your-model>)"
   ```
   It writes `docs/Reviews/<slug>-analysis.md` (slug = pid minus `:sur-`) following `analysis-report-form.md`
   — header (counts + acceptance, pulled from the DB), score-summary table, and one section per question
   from your findings. (The headless `assess-project!` writes this automatically after ingest.)

7. **Confirm + report.** Verify with `clj-nrepl-eval -p <port> "(study.study-db/get-study :<pid>)"`,
   then show the user the score table and the summary, and cite the `docs/Reviews/<slug>-analysis.md` path.

## Notes
- The scores are your judgment — reach independent conclusions; don't anchor on the reference.
- `:score` must be one of `:GREEN` `:YELLOW` `:RED`, with exactly one finding per question.
- `add-af-assessment!` validates and upserts the project node; re-running adds another assessment
  (cardinality many), so the trajectory is preserved.
- `:assessment/framework :AF-6` tags the methodology version; when the framework changes,
  update the doc reference and the `:framework` value so versions stay segmented.
