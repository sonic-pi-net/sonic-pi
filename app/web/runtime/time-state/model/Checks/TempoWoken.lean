-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions

#eval report ((check "tempo: sessions where a tempo change cuts a sleep short ('failed' counts them)" 2000 23 Tempo.tWoken))
