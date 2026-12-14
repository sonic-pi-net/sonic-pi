//--
// This file is part of Sonic Pi: http://sonic-pi.net
// Full project source: https://github.com/sonic-pi-net/sonic-pi
// License: https://github.com/sonic-pi-net/sonic-pi/blob/main/LICENSE.md
//
// Copyright 2026 by Sam Aaron (http://sam.aaron.name).
// All rights reserved.
//
// Permission is granted for use, copying, modification, and
// distribution of modified versions of this work as long as this
// notice is included.
//++

// The tempo box beside Link starts at Sonic Pi's default tempo, 120, and a
// double click puts it back there. Offscreen, on an engine that only records
// the tempos it is sent.

#include <catch2/catch_test_macros.hpp>

#include <QApplication>
#include <QMouseEvent>

#include <memory>
#include <vector>

#include "api/sonicpi_api.h"
#include "model/sonicpitheme.h"
#include "no_client.h"
#include "widgets/bpmscrubwidget.h"

namespace {

using namespace SonicPi;

struct TempoEngine : SonicPiAPI
{
    explicit TempoEngine(IAPIClient* client) : SonicPiAPI(client, APIProtocol::UDP, LogOption::Console) {}

    bool SetLinkBPM(double bpm) override
    {
        sent.push_back(bpm);
        return true;
    }

    std::vector<double> sent;
};

void doubleClick(QWidget& w)
{
    const QPointF at(w.width() / 2.0, w.height() / 2.0);
    QMouseEvent click(QEvent::MouseButtonDblClick, at, w.mapToGlobal(at),
                      Qt::LeftButton, Qt::LeftButton, Qt::NoModifier);
    QApplication::sendEvent(&w, &click);
}

} // namespace

TEST_CASE("tempo box: starts at 120 and a double click resets it to 120", "[bpm]")
{
    NoClient client;
    auto engine = std::make_shared<TempoEngine>(&client);
    SonicPiTheme theme(nullptr, "", QStringLiteral(SP_ROOT));
    BPMScrubWidget box(nullptr, engine, &theme, false);

    CHECK(box.getBPM() == 120.0);
    CHECK(box.text() == QStringLiteral("120.00 bpm"));

    box.setAndDisplayBPM(95.0);   // as when Link reports another tempo
    doubleClick(box);
    CHECK(box.getBPM() == 120.0);
    CHECK(box.text() == QStringLiteral("120.00 bpm"));
    REQUIRE(engine->sent.size() == 1);
    CHECK(engine->sent[0] == 120.0);
}
