-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions

#eval report ((check "RULE BROKEN: tempo changes delivered up to 40 late (expect failures)" 2000 24 (Tempo.tLive 40)))
