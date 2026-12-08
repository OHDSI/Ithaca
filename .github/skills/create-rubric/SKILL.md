---
name: create-rubric
description: Create a concise claims-based phenotype validation rubric (CSV of evidence rules, alternative explanations, hard exclusions) for a named condition using web evidence, self-review the whole rubric and revise it in one run, and optionally compare it with the existing rubric made by the pipeline's current model. Use when the user names a condition/phenotype and asks to create, draft, generate, review, or compare a rubric.
---

# Create a concise rubric for a condition

Input: a condition name. Optional: DX criteria for ER2, extra ER2 points (0-4), an output
directory. If DX criteria are not given, propose claims-based criteria (inpatient/ED vs
outpatient counts and spacing) and flag them as assumed.

## Workflow (run all stages in one response, in this order, writing each stage out)
Do not skip or merge stages; a review that is not written out does not count.

1. **Evidence gathering.** Before writing any rule, web-search/fetch sources per clinical area:
   diagnosis and specialist care, treatment (guidelines), utilization, complications/comorbidities,
   and mimics/alternative indications. Prefer guidelines and agency pages (NICE, NIMH, CDC, NIH,
   MedlinePlus, society guidelines). Limit to about 3-5 fetches per area. Keep a note of
   reason + URL per source. If a source is blocked, say so; never invent citations. If a rule has
   no direct source, label it "clinical reasoning, no direct source".
2. **Draft rubric.** Write the draft concise rubric (compact CSV, rules only need ruleId, type,
   score, criteria, neededConceptSets) following all rules below.
3. **Adversarial whole-rubric review.** Assume the draft has at least 5 defects and find them;
   do not defend it. Check every item in the checklist below, rule by rule, and list each defect
   with the affected ruleIds. If a subagent tool is available, run this review in a subagent that
   sees only the draft and the checklist.
4. **Revision.** Apply the fixes. Keep the original rule text, write the new rule, and record why.
5. **Final outputs** (see Output): the audit table, then the pipeline CSV.

### Review checklist
- No evidence rule other than ER1/ER2 whose only requirement is a phenotype diagnosis code
  (including a later-window repeat of the diagnosis); use treatment, provider, procedure,
  utilization or comorbidity patterns instead.
- Each criteria text matches its rationale (every drug, setting or exclusion named in the
  rationale appears in the criteria and in neededConceptSets).
- No alternative explanation merely duplicates a failed evidence rule (for example a single-date
  penalty when ER2 already requires multiple dates).
- Each AE/HE has an absence or presence condition that actually separates the mimic from true
  cases (not an unrelated treatment).
- Category balance: every applicable category has at least one rule; peri_index is not crowded
  with correlated rules; post_index has a non-diagnosis rule.
- Stacking: rules from one care pathway (for example three therapy rules) cannot by themselves,
  with ER1+ER2, reach the YES score; lower points or require another category.
- One deterministic linkage convention for "diagnosis on the same claim/visit": use "same date of
  service" (or one fixed day window) everywhere.
- Concept sets are explicit and granular: no umbrella sets, no parenthetical member lists, each
  entity in a rule has its own set listed in neededConceptSets (see Concept sets).
- Every window, count and spacing is explicit and relative to index; no vague words.
- Demographic or age conditions are stated explicitly where the rationale depends on them.
- Obvious mimics and common alternative indications have an AE rule.
- Rules too rare or payer-dependent to fire are merged into a related rule or dropped.
- No "caps decision" wording (caps are not enforced in code); state penalty size reasoning only.
- ER1, ER2 and AE1 are left unchanged and are not reviewed.

## Required reading (source of truth; read it, do not rely on memory)
1. `inst/prompts/scoringRubric.txt` - full rubric-writing rules (coverage, categories, tiers,
   multi-domain corroboration, alternative explanations, hard exclusions, numeric definitions).
2. `docs/RubricImprovementProcess.md` section 2 - rule types, fixed rules, index date, windows, concept sets.
3. `inst/prompts/rubricTypes.R` - rubric name/id conventions.

Treat placeholders in those files (for example `<RUBRIC_ID>`, DX criteria) as values you fill in.
If you cannot read workspace files, ask the user to paste them.

## Fixed items (do not invent, critique, or revise)
- rubric = `R1`, rubricName = `Comprehensive_MultiDomainClaimsValidation`,
  rubricYesScore = 10, rubricNoScore = 2.
- ER1: at least 1 diagnosis from `<condition>_DIAGNOSIS_CODES` within -5 to +5 days of index, 3 points.
- ER2: the DX criteria, 2 points plus the extra points (default 0).
- AE1: zero-occurrence penalty, -3: no code from `<condition>_DIAGNOSIS_CODES` or
  `<condition>_RELEVANT_DIAGNOSIS_CODES` within -30 to +30 days of index.
- Your own evidence rules start at ER3, alternative explanations at AE2, hard exclusions at HE1.
- Never add another phenotype diagnosis-code evidence rule.

## Rule requirements (details in scoringRubric.txt)
- Categories: peri_index, post_index, treatment, utilization, complications; several independent
  rules per applicable category; tiers strong / moderate / weak.
- YES needs at least 2 distinct categories (ER1 and ER2 together count as one, peri_index) and,
  where feasible, a strong-tier rule.
- Extensive, separate alternative-explanation rules (negative scores); hard exclusions rare.
- One clinical pattern per rule; no double counting; multiple pathways to YES.
- Every criteria text is SQL-translatable: explicit counts, day windows relative to index, spacing,
  visit setting, presence/absence. No vague words (frequent, shortly after, prolonged).
- Scores are integers.

## Concept sets
Name each set `<spelled_out_words>_<TYPE>`: lowercase words separated by underscores, then exactly
one controlled uppercase suffix: `DIAGNOSIS_CODES`, `PROCEDURE_CODES`, `MEDICATION_CODES`,
`VISIT_CODES`, `MEASUREMENT_CODES`, `DEVICE_CODES`, `PROVIDER_CODES` (e.g. `gout_DIAGNOSIS_CODES`,
`allopurinol_MEDICATION_CODES`, `inpatient_VISIT_CODES`). No abbreviations or acronyms, no doubled
type words (never `inpatient_visit_VISIT_CODES`), no `INFUSION_CODES`. Every visit type or excluded
event named in criteria needs its own set. List every set a rule needs in neededConceptSets,
comma-separated; reuse names.

One concept set per clinical entity. Never create a grouped or umbrella set (for example
`acute_provoking_insult_DIAGNOSIS_CODES`, `other_anxiety_disorder_DIAGNOSIS_CODES`,
`antiseizure_MEDICATION_CODES` covering many drugs or conditions, `chronic_pain_or_fibromyalgia_...`).
If a rule names several diagnoses, conditions, drugs, procedures or visit types, name each one in
the criteria as its own set joined with OR (for example `at least 1 code from
stroke_DIAGNOSIS_CODES OR intracranial_hemorrhage_DIAGNOSIS_CODES OR ...`) and list each in
neededConceptSets. Do not leave parenthetical lists of members in the criteria; every item in such
a list must be a set. Names with "or"/"and" joining entities are not allowed. Exception: a drug
class may be one set only if defined by a single ingredient-class concept (for example
`benzodiazepine_MEDICATION_CODES`); otherwise list ingredients separately.
Self-check before output: every noun phrase in criteria and rationale that defines which codes
count maps to a set in neededConceptSets, and every set in neededConceptSets appears in criteria.

## Output (no SQL)
Give two blocks, in this order.

**Block 1: audit table** (CSV, one row per rule of the draft and every added rule, same row order
as below) with columns:

ruleId,type,originalCriteria,originalScore,revisedCriteria,revisedScore,changeType,ruleRationale,changeRationale,webEvidence

- changeType is `unchanged`, `modified`, `dropped` or `added`. For `added`, leave original fields
  empty; for `dropped`, leave revised fields empty.
- changeRationale names the checklist item or evidence behind the change; empty for `unchanged`.
- webEvidence: the evidence-based reason plus the URL(s), or "clinical reasoning, no direct source".
- Fixed rules (ER1, ER2, AE1) are `unchanged` with no review.

**Block 2: pipeline CSV** (final revised rules only, dropped rules removed, ids renumbered
consecutively, no audit or evidence columns). One CSV code block with exactly these columns, in
this order:

condition,rubric,rubricName,rubricYesScore,rubricNoScore,ruleId,type,score,criteria,rationale,neededConceptSets,sqlStatement

- type is exactly one of: `evidenceRules`, `alternativeExplanations`, `hard_exclusion`.
- ruleIds: ER1, ER2, ER3..., AE1, AE2..., HE1...
- Row order (matches the pipeline's concise rubric): all hard_exclusion rows first (HE1, HE2, ...),
  then all alternativeExplanations rows (AE1, AE2, ...), then all evidenceRules rows (ER1, ER2, ...).
  Within each group, sort by the numeric part of ruleId (AE2 before AE10). Number each group
  consecutively with no gaps.
- score: integer; negative for alternativeExplanations; -100 for hard_exclusion.
- rationale: a specific clinical reason this rule exists for THIS condition, naming the actual
  drugs, procedures, diagnoses or care patterns and why they support or undermine the label.
  - Evidence rules: start with category and tier, then explain why the pattern indicates the
    condition and why it earns these points (specificity, guideline role, how often non-cases show it).
  - AE/HE: name the competing condition or indication, explain how it could produce the same
    claims evidence used elsewhere in this rubric (cite the evidence rule's pattern, not its id), and
    why the penalty size fits.
  - Generic restatements are not acceptable. Bad: "Alternative indication for antidepressant
    treatment." Good: "SSRIs and SNRIs such as duloxetine are
    first-line for fibromyalgia and chronic pain, so sustained antidepressant fills with these
    diagnoses and no psychotherapy or behavioral-health visits more likely reflect pain management
    than PTSD treatment; -3 because pain and PTSD often co-occur, so this is not disqualifying."
- sqlStatement: leave empty.
- Quote every text field, double inner quotes, one row per rule, no line breaks inside fields.

After the CSV give: assumptions (DX criteria, index event) and the distinct concept sets needed.
Offer to save the CSV as `<condition>_conciseRubric_<modelName>.csv` in the condition's folder
(never overwrite pipeline `_V#` files). Use camelCase for identifiers you introduce outside the
required column names.

## Comparison with the pipeline's current rubric (when one exists)
After producing the new rubric, look for the existing one:
- Folder: `<outputDirectory>/<condition>/` where outputDirectory is `general.outputDirectory` in the
  user's config YAML (template `inst/config_template.yaml`, default `P:/llm/rubrics`), or the
  directory the user gives.
- File: highest version of `<condition>_conciseRubric_V<N>.csv`.
- If none is found, say so and skip the comparison.

If found, read it and report, ignoring ER1, ER2 and AE1 (fixed, out of scope):
1. Counts by type for old vs new, and total positive points available (sum of evidence scores).
2. Coverage by evidence category (from the rationale text) and by tier, old vs new.
3. Rules matched on clinical concept (same criteria idea): old ruleId, new ruleId, score difference.
4. Rules only in the old rubric; rules only in the new rubric.
5. Alternative explanations and hard exclusions: only-old, only-new, notable penalty differences.
6. Compliance check of each rubric against the rules above (vague terms, missing numeric windows,
   single-category YES paths, double-counting risk, non-normalized concept-set names).
7. Concept sets used by one rubric but not the other.
8. A short judgement: which is stronger per area and what to merge, without declaring a winner by
   rule count alone.
Present counts in a markdown table and the rule matches in a second table. Do not modify the
existing pipeline files.
