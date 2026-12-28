-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.PromiseSessions

#eval do
  let mut s := 51
  let mut n := (0, 0, 0)
  for _ in [0:500] do
    let ((a, b, c), s') := Tempo.pHard.run s
    s := s'
    n := (n.1 + a, n.2.1 + b, n.2.2 + c)
  IO.println s!"{n.1} runs stopped for want of a promise; {n.2.1} of {n.2.2} changes came for a time already gone past"
