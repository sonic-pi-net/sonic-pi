-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions

#eval report ((check "tempo: threads on Link reach each beat together" 2000 22 (Tempo.tTogether false)))
