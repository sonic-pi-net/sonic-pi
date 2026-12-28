-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.PromiseSessions

#eval report ((check "RULE BROKEN: a get doesn't wait (expect failures)" 500 51 (Tempo.pSame Tempo.onlyWaits)))
#eval report ((check "RULE BROKEN: past a promise by a hair (expect failures)" 500 51 (Tempo.pSame Tempo.keen)))
