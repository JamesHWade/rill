# scans shows where a run got stuck

    Code
      writeLines(run_scan_report("stuck-orientation", scans::as_trajectory(stuck)))
    Output
      What happened in stuck-orientation:
       1. The model calls read_orientation_candidates: {}
       2. Reply to read_orientation_candidates: [{"entry_id":"eval-tram","document_id":"1ac406c10b25ad6f24d89c8f54ce730e946a3da152a9bb6300...
       3. The model calls submit_orientation: {"cards":[{"document_id":"68903fe1a9a62f6ed4fd5dfe0e3eb01c37d5aa457c7c428d934af93d5953c035...
       4. Rill refuses submit_orientation: Orientation Source Evidence was not in the inspected source text.
       5. The model calls submit_orientation: {"cards":[{"document_id":"68903fe1a9a62f6ed4fd5dfe0e3eb01c37d5aa457c7c428d934af93d5953c035...
       6. Rill refuses submit_orientation: Orientation Source Evidence was not in the inspected source text.
       7. The model calls submit_orientation: {"cards":[{"document_id":"68903fe1a9a62f6ed4fd5dfe0e3eb01c37d5aa457c7c428d934af93d5953c035...
      
      What scans found:
      - Turn failed: The turn ended with a failed status, an error, or a truncating finish reason.
      - Repeated tool call (steps 3, 5, 7): The same tool and arguments were requested repeatedly.
      - Suspicious tool loop (steps 3, 5, 7): Consecutive tool calls repeated the same tool and arguments.
      - Event error (step 4): The event reports an error or failed status.
      - Event error (step 6): The event reports an error or failed status.
      - Unresolved tool call (step 7): No subsequent tool result can be paired with this tool call.

