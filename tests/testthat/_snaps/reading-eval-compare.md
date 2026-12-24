# a comparison shows what got worse before any totals

    Code
      cat(reading_eval_comparison_report(comparison), sep = "\n")
    Output
      # Reading checks compared
      
      Before: one. After: two.
      
      ## Worse
      
      - **bad** (control): fail before, pass after. It has to fail, so don't trust the later run.
        - anchors: fail to pass.
      - **unclear**: pass before, unknown after
        - anchors: pass to unknown. Why.
      - **broken**: pass before, fail after
        - anchors: pass to fail. Why.
        - support: fail to pass.
      
      ## Unknown
      
      - **new**: Only the later run has this case.
      - **edited**: The two runs had different stories or questions.
      - **dropped**: Only the earlier run has this case.
      - **unclear**: the later run can't tell.
      
      ## Better
      
      - **fixed**: fail before, pass after
        - anchors: fail to pass.
      
      ## Read again
      
      - **bad**: the answer changed, so earlier readings of it don't count.
      - **unclear**: the answer changed, so earlier readings of it don't count.
      - **fixed**: the answer changed, so earlier readings of it don't count.
      - **broken**: the answer changed, so earlier readings of it don't count.
      
      ## Overall
      
      Of 4 cases with the same inputs in both runs, 3 passed before and 2 after. The control isn't counted.

