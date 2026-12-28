-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions

#eval report ((check "tempo: live = reference, and every thread right about the time" 2000 21 (Tempo.tLive 0)))
