-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.PromiseSessions

#eval report ((check "promises: the session is the one with every change there from the start (4 of 4)" 500 54 (Tempo.pSame Tempo.rule)))
