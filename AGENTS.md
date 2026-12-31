# SimLang development instructions

## GitHub qualification

Own the full implementation-to-qualification cycle for every SimLang development task. A published commit or feature branch does not complete the task.

After every push that triggers GitHub Actions:

1. Identify the workflow runs for the exact published commit. Verify the branch, head SHA and selected suites against the approved qualification and regression scope.
2. Monitor required workflows through completion. Inspect the actual completed job logs and retained artifacts, including native assertion results, source identity and package-check logs when applicable. Local macOS qualification cannot substitute for required GitHub Linux qualification.
3. Account for every failed assertion, infrastructure failure, configuration defect or regression. Diagnose its cause and correct it within the owner's authorization. Preserve unsuccessful runs and their evidence, including canceled attempts.
4. Requalify corrected candidates and inspect the completed results at the exact corrected commit. Report unresolved failures and any missing evidence explicitly. A milestone remains unqualified while any mandatory workflow is pending, failed, canceled or uninspected.
5. Report the exact source revisions, run and job IDs, suites, results and evidence links. Take responsibility for discovering and following up on visible GitHub failures.

Request owner intervention only when a correction requires a new scientific, mathematical, architectural or scope decision. Independent ChatGPT review remains the final verification and adoption gate after the development agent has completed its own qualification and evidence review.
