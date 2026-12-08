---
description: Create a concise rubric for a condition and compare it with the existing pipeline rubric
agent: agent
---
Use the create-rubric skill to create a concise rubric for: ${input:condition:Condition name}

Follow the skill's full workflow in one run: web evidence first, draft, adversarial whole-rubric review, revision. Output the audit table (original rule, revised rule, web evidence, rule rationale, change rationale) and then the pipeline CSV.

If an existing pipeline concise rubric for this condition is found, also produce the comparison described in the skill.
