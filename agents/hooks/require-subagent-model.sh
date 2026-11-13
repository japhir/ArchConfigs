#!/bin/bash
# PreToolUse on Agent: every subagent spawn names its model tier explicitly.
# Silent when model is sonnet/opus/fable (or subagent_type is fork, which inherits).
# Denies haiku or a missing model and hands the tier table back as the reason,
# so the rule costs zero context until the moment it applies.
#
# Tier wording grounded on one overnight run (runningplan, 2026-11-13, six
# subagents): sonnet did a fully specified slice in 82k tokens and built a
# renderer from a storyboard; opus did open implementation and the review that
# found the one blocker; fable was only worth it for a frame-by-frame review.
# The agent that looked, implemented and re-recorded in one context ended at
# 190k; split stages ended at 82k-147k. Revisit as models change.

INPUT=$(cat)
MODEL=$(echo "$INPUT" | jq -r '.tool_input.model // empty')
TYPE=$(echo "$INPUT" | jq -r '.tool_input.subagent_type // empty')

[ "$TYPE" = "fork" ] && exit 0
case "$MODEL" in sonnet|opus|fable) exit 0 ;; esac

if [ -z "$MODEL" ]; then WHY="no model: given"; else WHY="model: $MODEL is out of the rotation"; fi

jq -n --arg why "$WHY" '{
  hookSpecificOutput: {
    hookEventName: "PreToolUse",
    permissionDecision: "deny",
    permissionDecisionReason: ($why + ". Pick the tier by how much of the task is still undecided, not by its size, and retry with model: set.\n- sonnet: decided: the brief names the files, the seam and the done-check (a written recipe, a re-render, a sweep, a slice whose invariant and tests are spelled out).\n- opus: something inside is undecided: open-ended implementation, independent review, debugging.\n- fable: rarely: judging what matters is the task itself (reviewing an experience end to end, choosing direction).\nOne stage per agent (look, review, implement): hand over by report, not by a longer context.")
  }
}'
