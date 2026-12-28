-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.PromiseSessions

#eval report ((check "RULE BROKEN: nobody waits for a promise (expect failures)" 500 51 (Tempo.pSame fun _ _ _ _ => true)))
#eval report ((check "RULE BROKEN: only a get waits (expect failures)" 500 51 (Tempo.pSame Tempo.onlyGets)))
