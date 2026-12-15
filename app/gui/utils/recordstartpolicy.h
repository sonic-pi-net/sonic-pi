#ifndef RECORDSTARTPOLICY_H
#define RECORDSTARTPOLICY_H

namespace SonicPi {

// Whether a recording that has just started runs the code too: when the user
// wants it (the preference, on by default) and nothing is playing, so a take
// starts with the music. A performance under way is recorded as it is:
// running it again would play edits not yet run. The web decides the same
// (app/web/app/src/main.js toggleRecording). Consulted by
// MainWindow::recordingStarted(); dependency-free so it's unit-testable
// without a QApplication.
inline bool recordingRunsCode(bool preferred, bool anyRunLive)
{
    return preferred && !anyRunLive;
}

} // namespace SonicPi

#endif // RECORDSTARTPOLICY_H
