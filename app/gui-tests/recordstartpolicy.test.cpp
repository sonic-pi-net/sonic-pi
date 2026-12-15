// Tests for Record's run: a take started with nothing playing runs the code,
// unless the preference says not; one started mid-performance never does,
// since running again would play edits not yet run.

#include <catch2/catch_test_macros.hpp>

#include "utils/recordstartpolicy.h"

using SonicPi::recordingRunsCode;

TEST_CASE("a recording started with nothing playing runs the code", "[record]")
{
    CHECK(recordingRunsCode(true, false));
}

TEST_CASE("a recording started while a run is live records it as it is", "[record]")
{
    CHECK_FALSE(recordingRunsCode(true, true));
}

TEST_CASE("with the preference off, a recording never runs the code", "[record]")
{
    CHECK_FALSE(recordingRunsCode(false, false));
    CHECK_FALSE(recordingRunsCode(false, true));
}
