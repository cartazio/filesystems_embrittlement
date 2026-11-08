# Project working instructions

Load Carter's canonical `.agent` instructions and registry-linked sidecar.

The task is to model actual filesystem behavior, including errors and retries.
Do not introduce a prerequisite of designing an ideal filesystem contract.

Keep models and configurations in `models/`, scripts in `scripts/`, findings
in `notes/`, and machine-specific input captures in `evidence/`. Keep outputs
reproducible by deterministic or stochastic reruns out of Git; use ignored
`.generated/` for scratch, including guest transcripts and checker logs.
Do not commit TLC working files, rerunnable trial logs or duplicate bundles.
Retain distinctions between source inspection, model checks and kernel execution.
