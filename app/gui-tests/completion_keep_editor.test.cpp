// The editor itself: a word taken with the caret inside one keeps the rest of it. `sam|foo` and sample give samplefoo,
// with the caret between them, as v4's editor did; v5 took foo away with it. A word taken that already ends with the
// rest is not given it twice. The rule is completion_context.cpp keepsRestOfWord. Headless, offscreen.

#include <catch2/catch_test_macros.hpp>

#include <QApplication>
#include <QRegularExpression>
#include <QSettings>
#include <QTest>

#include "model/sonicpitheme.h"
#include "utils/scintilla_api.h"
#include "widgets/sonicpilexer.h"
#include "widgets/sonicpiscintilla.h"

namespace {

struct Editor
{
    SonicPiTheme* theme = new SonicPiTheme(nullptr, "", QStringLiteral(SP_ROOT));
    SonicPiLexer* lexer = new SonicPiLexer(theme);
    ScintillaAPI* api = new ScintillaAPI(lexer);
    QSettings keys{ QSettings::IniFormat, QSettings::UserScope, "sonic-pi.net", "gui-tests-keys" };
    SonicPiScintilla* ed = new SonicPiScintilla(lexer, theme, "", true, &keys);

    Editor()
    {
        // as the window gives them from the help pages (MainWindow): functions as keywords, samples as symbols
        for (const char* fn : { "sample", "sample_free", "sample_duration", "sleep" })
            api->addKeyword(ScintillaAPI::Func, fn);
        for (const char* s : { "ambi_choir", "ambi_drone", "ambi_piano", "bd_haus" })
            api->addSymbol(ScintillaAPI::Sample, s);
        ed->setText(QString());   // not the "loading" placeholder line
        ed->show();
        QApplication::processEvents();
    }

    // A window left open would count in a later test's last-window accounting.
    ~Editor()
    {
        delete ed;
        delete lexer;   // owns the api
        delete theme;
        QApplication::processEvents();
    }

    // Type the text a key at a time, as a person does; the popup follows.
    void type(const QString& s)
    {
        QTest::keyClicks(ed, s);
        QApplication::processEvents();
    }

    int caretColumn()
    {
        int line = 0, col = 0;
        ed->getCursorPosition(&line, &col);
        return col;
    }
};

} // namespace

TEST_CASE("a word taken in front of other text keeps that text, the caret between them", "[completion][editor]")
{
    Editor e;
    e.ed->setText("foo");
    e.ed->setCursorPosition(0, 0);
    e.type("sam");
    REQUIRE(e.ed->completionActive());
    e.ed->acceptCompletionPopup();
    const QString code = e.ed->text().trimmed();
    CHECK(QRegularExpression("^sample\\w*foo$").match(code).hasMatch());
    CHECK(e.caretColumn() == code.length() - 3);   // before foo
}

TEST_CASE("a word taken that already ends with the text after the caret has it once", "[completion][editor]")
{
    Editor e;
    e.ed->setText("sample :oir");
    e.ed->setCursorPosition(0, 8);    // :|oir
    e.type("amb");                    // :amb|oir: of these samples, only :ambi_choir has those letters in turn
    REQUIRE(e.ed->completionActive());
    e.ed->acceptCompletionPopup();
    CHECK(e.ed->text().trimmed() == "sample :ambi_choir");
}

TEST_CASE("the preview of a word keeps the text after the caret, as taking it does", "[completion][editor]")
{
    Editor e;
    e.ed->setText("foo");
    e.ed->setCursorPosition(0, 0);
    e.type("sam");
    REQUIRE(e.ed->completionActive());
    QTest::keyClick(e.ed, Qt::Key_Down);   // the next row, shown in the code
    QApplication::processEvents();
    const QString shown = e.ed->text().trimmed();
    CHECK(shown.startsWith("sample"));
    CHECK(shown.endsWith("foo"));
    CHECK(e.caretColumn() == shown.length() - 3);
    QTest::keyClick(e.ed, Qt::Key_Return);
    QApplication::processEvents();
    CHECK(e.ed->text().trimmed() == shown);
    CHECK(e.caretColumn() == shown.length() - 3);
}

TEST_CASE("a key typed over a preview goes in where the caret was, not at the word's end", "[completion][editor]")
{
    Editor e;
    e.ed->setText("foo");
    e.ed->setCursorPosition(0, 0);
    e.type("sam");
    REQUIRE(e.ed->completionActive());
    QTest::keyClick(e.ed, Qt::Key_Down);
    QApplication::processEvents();
    e.type("p");
    CHECK(e.ed->text().trimmed() == "sampfoo");
    CHECK(e.caretColumn() == 4);
}

TEST_CASE("a word taken with nothing typed before the caret takes the place of the one there", "[completion][editor]")
{
    Editor e;
    e.ed->setText(":bd_haus");
    e.ed->setCursorPosition(0, 0);
    e.type("sample ");   // sample |:bd_haus: the space brings up the samples
    REQUIRE(e.ed->completionActive());
    e.ed->acceptCompletionPopup();
    CHECK(QRegularExpression("^sample :\\w+$").match(e.ed->text().trimmed()).hasMatch());
}
