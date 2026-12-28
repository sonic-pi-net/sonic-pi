-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions

#eval report ((check "RULE BROKEN: only the newest tempo line kept (expect failures)" 2000 25 (Tempo.tTogether true)))
