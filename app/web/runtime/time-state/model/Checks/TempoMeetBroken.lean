-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions

#eval report ((check "RULE BROKEN: each wake time rounded up to a whole tick (expect failures)" 2000 28 (Tempo.tMeet Tempo.whole)))
