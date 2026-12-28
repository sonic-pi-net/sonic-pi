-- SPDX-License-Identifier: AGPL-3.0-or-later
import Checks.TempoSessions

#eval report ((check "tempo: threads that sleep as long meet, through different BPMs and a cue" 2000 27 (Tempo.tMeet Tempo.exact)))
