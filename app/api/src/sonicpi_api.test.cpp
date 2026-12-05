#include <cassert>
#include <cstdlib>
#include <fstream>
#include <iostream>
#include <iterator>
#include <catch2/catch_test_macros.hpp>

#include <api/sonicpi_api.h>
#include <api/logger.h>

#include "config.h"

using namespace SonicPi;
using namespace std::chrono;

class APIClient : public IAPIClient
{
    virtual void Report(const MessageInfo& message) override
    {
        /*std::cout << "[TestClient] : MultiMessage" << std::endl;
        for (auto& arg : message.messages)
        {
            std::cout << "[TestClient] :    " << arg.s << std::endl;
        }*/
    }
    virtual void Cue(const CueInfo& info) override
    {
        std::cout << "[TestClient] : " << info.time << " " << info.id << " " << info.address << " " << info.args << std::endl;
    }
    virtual void AudioDataAvailable(ProcessedAudioPtr audio) override
    {
        //std::cout << "[TestClient] : Audio Data" ;
    }

    // Inherited via IAPIClient
    virtual void Status(const StatusInfo& info) override
    {
        std::cout << info.id << " " << int(info.type);
    }
    virtual void Midi(const MidiInfo& info) override
    {
        std::cout << info.portInfo;
    }
    virtual void Version(const VersionInfo& info) override
    {
        std::cout << info.version;
    }

    virtual void Buffer(const BufferInfo& info) override
    {
        std::cout << info.content;
    }

    virtual void ActiveLinks(const int numLinks) override
    {
        std::cout << numLinks;
    }

    virtual void BPM(const double bpm) override
    {
        std::cout << bpm;
    }

    virtual void Scsynth(const ScsynthInfo& scsynthInfo) override
    {
        std::cout << scsynthInfo.text;
    }

    virtual void AudioDevices(const AudioDevicesInfo& devicesInfo) override
    {
    }

    virtual void AudioInputDevices(const AudioInputDevicesInfo& devicesInfo) override
    {
    }

    virtual void AudioDeviceConfig(const AudioDeviceConfigInfo& configInfo) override
    {
    }

    virtual void SupersonicSetup(int sampleRate, int bufferSize) override
    {
    }

    virtual void SpiderReady() override
    {
    }

};

namespace
{

// Sets an environment variable for this process and the processes it starts
// (the daemon, the engine, the runtime). An empty value unsets it.
void SetEnv(const char* name, const char* value)
{
#if defined(WIN32)
    _putenv_s(name, value);
#else
    if (*value)
        setenv(name, value, 1);
    else
        unsetenv(name);
#endif
}

} // namespace

// Boots the daemon, the engine and the runtime the way the GUI does, and
// checks that Init and Boot succeed and WaitUntilReady returns true. The
// REQUIRE for this was commented out until 30 Nov 2026, so the case passed
// whether Sonic Pi started or not, and on runners with no audio device it
// did not start.
//
// With SONIC_PI_ENV=test the daemon starts the engine with --headless
// (bin/daemon.rb), so this case opens no audio device on any machine.
TEST_CASE("Init", "API")
{
    SetEnv("SONIC_PI_ENV", "test");
    // A temporary SONIC_PI_HOME, so the boot reads no user's settings and
    // writes its logs to a directory this case deletes.
    const fs::path home = fs::temp_directory_path() / "sonic-pi-api-init-test";
    fs::remove_all(home);
    fs::create_directories(home);
    SetEnv("SONIC_PI_HOME", home.string().c_str());

    APIInitResult initResult = APIInitResult::TerminalError;
    APIBootResult bootResult = APIBootResult::TerminalError;
    bool ready = false;
    std::string logs;
    {
        APIClient client;
        SonicPiAPI api(&client, APIProtocol::UDP, LogOption::File);

        REQUIRE(api.Init("bad-path") == APIInitResult::TerminalError);
        REQUIRE(api.Init(".") == APIInitResult::TerminalError);

        // Pass the valid path to the root sonic pi folder
        initResult = api.Init(fs::path(APP_ROOT) / "..");
        if (initResult == APIInitResult::Successful)
        {
            bootResult = api.Boot();
            if (bootResult == APIBootResult::Successful)
                ready = api.WaitUntilReady();
        }

        api.Shutdown();
        logs = api.GetLogs();
    }
    // Boot sends std::cout to gui.log in the home, and only the API object's
    // destructor sends it back and closes the file. So the logs are printed,
    // and the home deleted, only now: Windows will not delete an open file.
    SetEnv("SONIC_PI_ENV", "");
    SetEnv("SONIC_PI_HOME", "");

    std::cout << "Logs: " << std::endl
              << logs << std::flush;
    std::string daemonLog;
    {
        std::ifstream f(home / ".sonic-pi" / "log" / "daemon.log");
        daemonLog.assign(std::istreambuf_iterator<char>(f), std::istreambuf_iterator<char>());
    }
    std::error_code removeError;
    fs::remove_all(home, removeError);

    // Checked after printing the logs, so a failed boot's logs are in the
    // test output.
    REQUIRE(initResult == APIInitResult::Successful);
    REQUIRE(bootResult == APIBootResult::Successful);
    REQUIRE(ready);
    // Once the API object has gone and the daemon has exited, nothing may
    // still have a file in the home open.
    INFO("removing " << home.string() << ": " << removeError.message());
    REQUIRE_FALSE(removeError);
    // The daemon stops SuperSonic by closing its stdin (--exit-when-stdin-closes). SuperSonic then shuts down by
    // itself and closes its audio device, instead of being killed. On Windows, where no TERM reaches a
    // process, killing it was the daemon's only way until 5.1.
    INFO(daemonLog);
    CHECK(daemonLog.find("shut down after its stdin closed") != std::string::npos);
}

// A home directory containing non-ASCII characters must be usable end to
// end: every layer that handles the path as narrow bytes has to agree on
// the encoding (UTF-8), or the writability probe and the created
// directories end up referring to differently-named locations.
TEST_CASE("Init with non-ASCII home dir", "API")
{
    // "sptest-é-ü" as explicit UTF-8 bytes, so the assertion doesn't
    // depend on this source file's execution charset.
    const std::string dirName = "sptest-\xC3\xA9-\xC3\xBC";
    fs::path home = fs::temp_directory_path() / dirName;

    // Sweep every sptest-* entry, mangled leftovers included, so the
    // sibling scan below starts from a known-clean state.
    for (const auto& entry : fs::directory_iterator(home.parent_path()))
    {
        if (entry.path().filename().string().rfind("sptest-", 0) == 0)
        {
            fs::remove_all(entry.path());
        }
    }
    fs::create_directories(home);
    SetEnv("SONIC_PI_HOME", home.string().c_str());

    APIClient client;
    SonicPiAPI api(&client, APIProtocol::UDP, LogOption::File);
    APIInitResult result = api.Init(fs::path(APP_ROOT) / "..");
    api.Shutdown();

    SetEnv("SONIC_PI_HOME", "");

    REQUIRE(result == APIInitResult::Successful);

    // The probe must have created the log tree under the real directory,
    // not under a mangled sibling.
    REQUIRE(fs::exists(home / ".sonic-pi" / "log"));

    fs::path parent = home.parent_path();
    for (const auto& entry : fs::directory_iterator(parent))
    {
        auto name = entry.path().filename().string();
        if (name.rfind("sptest-", 0) == 0)
        {
            REQUIRE(name == dirName);
        }
    }

    fs::remove_all(home);
}
