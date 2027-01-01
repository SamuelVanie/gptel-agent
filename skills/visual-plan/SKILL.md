---
name: visual-plan
description: Prepare a read-only implementation plan for the interactive change map and code tour.
disable-model-invocation: true
---

Plan only. Preserve decisions and requested output schemas. Start with `# Plan: Title`, the goal or blocker and exact edit paths. Derive scope from requested edits, never the project inventory. “No other files” limits even helpers and tests to those edit paths. Flag conflicts.

Use one concise section per step starting at S1. Keep IDs stable across revisions.

## S2 Short action
After: S1
Today: `file:line` symbol and how it works now.
Proposed: What changes and why, with a tiny fenced pseudocode sketch, sample diff or exact values.
Related: `file:line` caller or test and how it connects.
Check: Setup, action → expected result.

Verify project-relative citations. Label new files. Omit unused fields. After lists prerequisite IDs separated by commas. Collect shared decisions, risks and verification once under `## Notes` if needed. Emacs draws the map and reads source locally. Skip HTML, pasted source and full implementations.
