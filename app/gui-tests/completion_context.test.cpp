// Tests for the shared completion line scanner — the single source of truth for
// "is the caret inside a string / comment, and how deep in brackets". It replaces
// the two divergent ad-hoc scanners (the suppression scan in updateCompletion and
// the modifier-strip scan in apiContext) and fixes escaped-quote tracking.

#include <catch2/catch_test_macros.hpp>

#include "utils/completion_context.h"

using SonicPi::LineScan;
using SonicPi::scanLineToCaret;
using SonicPi::tokenEndAtCaret;
using SonicPi::lineToContext;
using SonicPi::keepsRestOfWord;

// The partial being completed = the last token lineToContext produces. text(line)
// from the editor arrives WITH its trailing newline, so these cases include it.
static QString partialAt(const QString& line, int caret)
{
    const QStringList ctx = lineToContext(line, caret);
    return ctx.isEmpty() ? QString() : ctx.last();
}

TEST_CASE("plain code is neither string nor comment", "[completion][scan]")
{
    const LineScan s = scanLineToCaret("play 60", 7);
    CHECK_FALSE(s.inString);
    CHECK_FALSE(s.inComment);
    CHECK(s.bracketDepth == 0);
    CHECK(s.openQuoteCol == -1);
}

TEST_CASE("caret inside an unterminated double-quoted string", "[completion][scan]")
{
    const QString line = "cue \"/link";   // cue "/link  (caret at end)
    const LineScan s = scanLineToCaret(line, line.length());
    CHECK(s.inString);
    CHECK(s.quote == QChar('"'));
    CHECK(s.openQuoteCol == 4);            // the opening quote position
    CHECK_FALSE(s.inComment);
}

TEST_CASE("single-quoted string is tracked too", "[completion][scan]")
{
    const QString line = "sample 'loop";
    const LineScan s = scanLineToCaret(line, line.length());
    CHECK(s.inString);
    CHECK(s.quote == QChar('\''));
}

TEST_CASE("a closed string leaves the caret back in code", "[completion][scan]")
{
    const QString line = "cue \"x\" ";       // cue "x"  (caret after the space)
    const LineScan s = scanLineToCaret(line, line.length());
    CHECK_FALSE(s.inString);
    CHECK(s.openQuoteCol == -1);
}

TEST_CASE("escaped quote does NOT close the string (the bug fix)", "[completion][scan]")
{
    const QString line = "cue \"a\\\"b";     // cue "a\"b  (caret at end, still open)
    const LineScan s = scanLineToCaret(line, line.length());
    CHECK(s.inString);
    CHECK(s.quote == QChar('"'));
    CHECK(s.openQuoteCol == 4);
}

TEST_CASE("a '#' outside a string starts a comment", "[completion][scan]")
{
    const QString line = "play 60 # foo";
    const LineScan s = scanLineToCaret(line, line.length());
    CHECK(s.inComment);
    CHECK_FALSE(s.inString);
}

TEST_CASE("a '#' INSIDE a string is not a comment", "[completion][scan]")
{
    const QString line = "cue \"a#b";        // cue "a#b
    const LineScan s = scanLineToCaret(line, line.length());
    CHECK(s.inString);
    CHECK_FALSE(s.inComment);
}

TEST_CASE("unclosed bracket increases depth; balanced returns to zero", "[completion][scan]")
{
    CHECK(scanLineToCaret("play (scale 60,", 15).bracketDepth == 1);
    CHECK(scanLineToCaret("foo(bar)", 8).bracketDepth == 0);
    CHECK(scanLineToCaret("a([{", 4).bracketDepth == 3);
}

TEST_CASE("brackets inside a string do not count", "[completion][scan]")
{
    const QString line = "cue \"a(b[c";
    const LineScan s = scanLineToCaret(line, line.length());
    CHECK(s.inString);
    CHECK(s.bracketDepth == 0);
}

TEST_CASE("scan stops at the caret column, ignoring text after it", "[completion][scan]")
{
    const QString line = "cue \"x\" play";   // caret placed INSIDE the first string
    const LineScan s = scanLineToCaret(line, 6); // between the x and the closing quote
    CHECK(s.inString);
}

TEST_CASE("tokenEndAtCaret extends over the token around the caret", "[completion][token]")
{
    // Caret in the middle of a number/word sees the whole token, not just what's
    // before it: `lpf: 7|0` completes 70, not 7.
    CHECK(tokenEndAtCaret("lpf: 70", 6) == 7);   // between 7 and 0
    CHECK(tokenEndAtCaret("lpf: 70", 5) == 7);   // just after the space
    CHECK(tokenEndAtCaret("sample :ambi_choir", 11) == 18);  // inside the symbol
}

TEST_CASE("tokenEndAtCaret stops at separators, including the newline", "[completion][token]")
{
    // The regression: text(linenum) carries a trailing newline. A caret at end of
    // line must NOT extend across it (that made the partial "\n" and shoved the
    // completion span back onto the preceding space, gluing `pan:0.5`).
    CHECK(tokenEndAtCaret("pan: \n", 5) == 5);       // caret after space, before \n
    CHECK(tokenEndAtCaret("pan: 0.5\n", 8) == 8);    // caret after value, before \n
    CHECK(tokenEndAtCaret("pan: \r\n", 5) == 5);     // CRLF too
    CHECK(tokenEndAtCaret("lpf: 70,pan", 7) == 7);   // stops at the comma
}

TEST_CASE("partial is the whole token around a mid-token caret", "[completion][token]")
{
    CHECK(partialAt("lpf: 70", 6) == "70");
    CHECK(partialAt("sample :ambi_choir", 11) == ":ambi_choir");
}

TEST_CASE("end-of-line partial is empty despite the trailing newline", "[completion][token]")
{
    // With the caret right after `pan: ` the partial is empty (a fresh value slot),
    // NOT "\n" — the bug that ate the space after the opt colon.
    CHECK(partialAt("sample :ambi_choir, pan: \n", 25) == "");
    CHECK(partialAt("pan: \n", 5) == "");
    CHECK(partialAt("sample :ambi_choir, pan: 0.5\n", 28) == "0.5");
}

TEST_CASE("a string is one token, spaces and all", "[completion][token]")
{
    // A plugin parameter or MIDI port is named `"Filter 1 Cutoff"`: the
    // string being typed is the partial to replace, whole, and a finished
    // one counts as a single argument.
    const QString typing = "track_control \"Filter 1 Cut";
    CHECK(lineToContext(typing, typing.length())
          == QStringList{ "track_control", "\"Filter 1 Cut" });
    const QString done = "track_control \"Filter 1 Cutoff\", ";
    CHECK(lineToContext(done, done.length())
          == QStringList{ "track_control", "\"Filter 1 Cutoff\"", "" });
    // An escaped quote stays inside; a single-quoted string is one token too.
    const QString esc = "midi_note_on 60, port: \"say \\\"hi\\\" (loud)\", ";
    CHECK(lineToContext(esc, esc.length())
          == QStringList{ "midi_note_on", "60", "port:", "\"say \\\"hi\\\" (loud)\"", "" });
    const QString single = "puts 'a b', ";
    CHECK(lineToContext(single, single.length()) == QStringList{ "puts", "'a b'", "" });
}

TEST_CASE("caret directly after a closing bracket/quote suppresses completion", "[completion][closed]")
{
    using SonicPi::caretAfterClosedValue;
    // The regression: typing the trailing ')' of `control s, phase_offset: rand(1)`
    // popped the opts list, so Return inserted an opt instead of a newline.
    const QString line = "control s, phase_offset: rand(1)";
    CHECK(caretAfterClosedValue(line, line.length()));

    CHECK(caretAfterClosedValue("play [60, 64]", 13));
    CHECK(caretAfterClosedValue("puts({a: 1})", 12));
    CHECK(caretAfterClosedValue("play \"foo\"", 10));
    CHECK(caretAfterClosedValue("play 'foo'", 10));
}

TEST_CASE("ordinary positions do not read as a closed value", "[completion][closed]")
{
    using SonicPi::caretAfterClosedValue;
    CHECK_FALSE(caretAfterClosedValue("", 0));
    CHECK_FALSE(caretAfterClosedValue("synth :sine, ", 13));   // after ", " - opt slot
    CHECK_FALSE(caretAfterClosedValue("control s, phase_offset: rand(1) ", 33)); // separator typed
    CHECK_FALSE(caretAfterClosedValue("play (scale ", 12));    // inside an open call
    CHECK_FALSE(caretAfterClosedValue("play 60", 7));          // after a plain value
}

// A word taken with the caret inside one keeps the rest of it, after the caret: `sam|foo` and sample give samplefoo, as
// v4's editor did (Scintilla's default) and as editors do. Not when the word taken already ends with that rest
// (`:ambi_ch|oir` and :ambi_choir: no oir twice), not for a value, a number or a string, which is replaced whole
// (`lpf: 7|0` completes 70), and not with nothing typed before the caret (`sample |:bd_haus`). The web editor's
// completion-context.test.mjs has the same cases.
TEST_CASE("keepsRestOfWord keeps the text after the caret when a word is taken", "[completion][token]")
{
    CHECK(keepsRestOfWord("sam", "foo", "sample_free"));
    CHECK(keepsRestOfWord("sam", "foo", "sample"));
    CHECK(keepsRestOfWord(":amb", "foo", ":ambi_choir"));
}

TEST_CASE("keepsRestOfWord does not double a rest the word taken already ends with", "[completion][token]")
{
    CHECK_FALSE(keepsRestOfWord(":ambi_ch", "oir", ":ambi_choir"));
    CHECK_FALSE(keepsRestOfWord("am", ":", "amp:"));
    CHECK_FALSE(keepsRestOfWord("x", "sample", "sample"));
}

TEST_CASE("keepsRestOfWord has nothing to keep with the caret at the end of the word", "[completion][token]")
{
    CHECK_FALSE(keepsRestOfWord("sam", "", "sample"));
}

TEST_CASE("keepsRestOfWord puts a word in the place of the one after the caret when nothing is typed before it", "[completion][token]")
{
    CHECK_FALSE(keepsRestOfWord("", ":bd_haus", ":ambi_choir"));
}

TEST_CASE("keepsRestOfWord replaces a value whole: a number or a string", "[completion][token]")
{
    CHECK_FALSE(keepsRestOfWord("7", "0", "75"));
    CHECK_FALSE(keepsRestOfWord("0.2", "5", "0.25"));
    CHECK_FALSE(keepsRestOfWord("-0.", "5", "-0.5"));
    CHECK_FALSE(keepsRestOfWord("\"/c", "xx", "\"/cue/beat\""));
    CHECK_FALSE(keepsRestOfWord("'/c", "xx", "'/cue/beat'"));
}
