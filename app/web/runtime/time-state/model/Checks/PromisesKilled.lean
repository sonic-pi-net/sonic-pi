-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.PromiseSessions

#eval report ((check "promises, with threads killed: as if each had stopped there by itself" 500 71 (Tempo.pKilled 0)))
#eval IO.println s!"    killed, and of those, waiting for something: {((Tempo.pKilledCount 200).run 71).1}"
#eval report ((check "RULE BROKEN: one place later (expect failures)" 500 71 (Tempo.pKilled 1)))
