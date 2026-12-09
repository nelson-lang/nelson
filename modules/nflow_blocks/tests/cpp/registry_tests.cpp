//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "test_helpers.hpp"
#include <algorithm>
#include <chrono>
#include <cctype>
#include <filesystem>
#include <fstream>
#include <nlohmann/json.hpp>
#include <set>
//=============================================================================
using namespace nflow_tests;
//=============================================================================
using Nelson::NFlow::Phase;
TEST_CASE("BlockRegistry registers every builtin runtime handler")
{
    ensureHandlersRegistered();
    auto& reg = BlockRegistry::instance();

    const std::vector<std::string> expected = { "Constant", "Step", "Ramp", "impulse", "Sin",
        "chirp", "UniformRandomNumber", "Clock", "FromFile", nflow::kLabelSource, "ManualSwitch",
        "Gain", "Sum", "Product", "Abs", "UnaryMinus", "Bias", "MinMax", "Math", "Rounding",
        "Signum", "Sqrt", "Trigonometry", "DotProduct", "crossProduct", "Lookup_n-D",
        "LookupNDDirect", "Logic", "CompareToConstant", "CompareToZero", "RelationalOperator",
        "MultiPortSwitch", "Saturate", "DeadZone", "Quantizer", "Switch", "RateLimiter", "Backlash",
        "Integrator", "TransferFcn", "TransportDelay", "StateSpace", "lpf", "hpf", "Derivative",
        "PID1dof", "ZeroOrderHold", "foh", "DiscreteTransferFcn", "Delay", "DiscreteStateSpace",
        "UnitDelay", "Difference", "Scope", "xyScope", "xyzScope", nflow::kLabelSink, "Terminator",
        nflow::kDisplay, "SubSystem" };

    for (const auto& type : expected) {
        CHECK(static_cast<bool>(reg.getHandler(type)));
    }
}
//=============================================================================
TEST_CASE("BlockRegistry exposes expected handler phases")
{
    ensureHandlersRegistered();
    auto& reg = BlockRegistry::instance();

    const std::vector<std::string> outputOnly = { "Constant", "Step", "Ramp", "impulse", "Sin",
        "chirp", "UniformRandomNumber", "Clock", nflow::kLabelSource, "ManualSwitch" };
    for (const auto& type : outputOnly) {
        CHECK(reg.hasPhase(type, Phase::OUTPUT));
        CHECK_FALSE(reg.hasPhase(type, Phase::ALGEBRAIC));
    }

    const std::vector<std::string> algebraic = { "Gain", "Sum", "Product", "Abs", "UnaryMinus",
        "Bias", "MinMax", "Math", "Rounding", "Signum", "Sqrt", "Trigonometry", "Lookup_n-D",
        "LookupNDDirect", "Logic", "CompareToConstant", "CompareToZero", "RelationalOperator",
        "MultiPortSwitch", "Saturate", "DeadZone", "Quantizer", "Switch" };
    for (const auto& type : algebraic) {
        CHECK(reg.hasPhase(type, Phase::ALGEBRAIC));
    }

    const std::vector<std::string> stateful = { "FromFile", "Integrator", "TransferFcn",
        "TransportDelay", "StateSpace", "lpf", "hpf", "Delay", "UnitDelay", "SubSystem" };
    for (const auto& type : stateful) {
        CHECK(reg.hasPhase(type, Phase::INIT));
        CHECK(reg.hasPhase(type, Phase::OUTPUT));
    }

    // derivative and the discrete difference / detect* family are stateful
    // DIRECT-FEEDTHROUGH blocks: their output reads the current input, so it is
    // produced in the topologically ordered ALGEBRAIC phase (UPDATE advances the
    // stored previous input), NOT the declaration-ordered OUTPUT phase.
    // rate / backlash / Relay answer the current input and only carry the
    // committed value as memory, and a ZeroOrderHold takes its sample AT the hit instant;
    // reading their committed state back as the output would delay each of them
    // by a step.
    // DiscreteTransferFcn, foh and DiscreteStateSpace answer the current input the same way.
    // (PID1dof also registers OUTPUT: a discrete-time PID without feedthrough
    // answers from its states there, see BlockMetadata::algebraicInstance.)
    const std::vector<std::string> feedthroughInAlgebraic
        = { "Derivative", "Difference", "DetectChange", "DetectRisePositive", "DetectFallNegative",
              "DetectIncrease", "DetectDecrease", "RateLimiter", "Backlash", "Relay",
              "ZeroOrderHold", "DiscreteTransferFcn", "foh", "DiscreteStateSpace" };
    for (const auto& type : feedthroughInAlgebraic) {
        CHECK(reg.hasPhase(type, Phase::INIT));
        CHECK(reg.hasPhase(type, Phase::ALGEBRAIC));
        CHECK(reg.hasPhase(type, Phase::UPDATE));
        CHECK_FALSE(reg.hasPhase(type, Phase::OUTPUT));
    }

    CHECK(reg.hasPhase("Scope", Phase::AFTER_STEP));
    CHECK(reg.hasPhase("xyScope", Phase::AFTER_STEP));
    CHECK(reg.hasPhase("xyzScope", Phase::AFTER_STEP));
    CHECK(reg.hasPhase(nflow::kDisplay, Phase::AFTER_STEP));
}
//=============================================================================
TEST_CASE("BlockRegistry search paths are ordered and idempotent")
{
    namespace fs = std::filesystem;
    auto& reg = BlockRegistry::instance();
    const auto suffix = std::chrono::steady_clock::now().time_since_epoch().count();
    const fs::path tempRoot
        = fs::current_path() / "temp" / ("nflow_registry_" + std::to_string(suffix));
    const fs::path firstRoot = tempRoot / "first";
    const fs::path secondRoot = tempRoot / "second";
    fs::create_directories(firstRoot / "alpha");
    fs::create_directories(secondRoot / "duplicate");
    fs::create_directories(secondRoot / "reserved");
    {
        std::ofstream(firstRoot / "alpha" / "library.json")
            << R"({"id":"custom.alpha","title":"First","blocks":[]})";
        std::ofstream(secondRoot / "duplicate" / "library.json")
            << R"({"id":"custom.alpha","title":"Second","blocks":[]})";
        std::ofstream(secondRoot / "reserved" / "library.json")
            << R"({"id":"builtin.invalid","title":"Reserved","blocks":[]})";
    }

    std::string duplicateFirstRoot = firstRoot.string();
#ifdef _WIN32
    std::transform(duplicateFirstRoot.begin(), duplicateFirstRoot.end(), duplicateFirstRoot.begin(),
        [](unsigned char value) { return static_cast<char>(std::toupper(value)); });
#endif

    CHECK(reg.setSearchPaths({ firstRoot.string(), secondRoot.string(), duplicateFirstRoot,
              (tempRoot / "unavailable").string() })
        == 1);
    CHECK(reg.searchPaths().size() == 3);
    REQUIRE(reg.discoveredManifests().size() == 1);
    auto manifest = nlohmann::json::parse(reg.discoveredManifests().front());
    CHECK(manifest.value("title", "") == "First");
    CHECK(fs::path(manifest.value("_dir", "")).lexically_normal()
        == (firstRoot / "alpha").lexically_normal());
    CHECK(reg.discoveryMessages().size() == 3);

    std::ofstream(firstRoot / "alpha" / "library.json")
        << R"({"id":"custom.alpha","title":"Updated","blocks":[]})";
    reg.scanDirectory(firstRoot.string());
    CHECK(reg.discoveredManifests().size() == 1);
    manifest = nlohmann::json::parse(reg.discoveredManifests().front());
    CHECK(manifest.value("title", "") == "Updated");

    reg.setSearchPaths({ (firstRoot / "alpha").string() });
    REQUIRE(reg.searchPaths().size() == 1);
    CHECK(fs::path(reg.searchPaths().front()).lexically_normal() == firstRoot.lexically_normal());
    CHECK(reg.discoveredManifests().size() == 1);

    fs::create_directories(tempRoot / "invalid" / "broken");
    std::ofstream(tempRoot / "invalid" / "broken" / "library.json") << "not-json";
    reg.setSearchPaths({ (tempRoot / "invalid").string() });
    CHECK(reg.discoveredManifests().empty());
    CHECK(reg.discoveryMessages().size() == 1);

    // A manifest of another format generation is reported and ignored.
    fs::create_directories(tempRoot / "formats" / "old");
    fs::create_directories(tempRoot / "formats" / "current");
    std::ofstream(tempRoot / "formats" / "old" / "library.json")
        << R"({"id":"custom.old","title":"Old","format":"nflow-1","blocks":[]})";
    std::ofstream(tempRoot / "formats" / "current" / "library.json")
        << R"({"id":"custom.current","title":"Current","format":"nflow-3","blocks":[]})";
    reg.setSearchPaths({ (tempRoot / "formats").string() });
    REQUIRE(reg.discoveredManifests().size() == 1);
    CHECK(nlohmann::json::parse(reg.discoveredManifests().front()).value("id", "")
        == "custom.current");
    REQUIRE(reg.discoveryMessages().size() == 1);
    CHECK(reg.discoveryMessages().front().find("'nflow-1'") != std::string::npos);

    reg.setSearchPaths({});
    CHECK(reg.searchPaths().empty());
    CHECK(reg.discoveredManifests().empty());
    fs::remove_all(tempRoot);
}
//=============================================================================
//=============================================================================
// A manifest the validator refuses is reported and not loaded.
static std::vector<std::string>
refuseRejectedLibrary(const nlohmann::json& manifest)
{
    if (manifest.value("id", "") == "custom.rejected") {
        return { "/blocks/0: first problem", "/blocks/1: second problem" };
    }
    return {};
}
//=============================================================================
TEST_CASE("BlockRegistry ignores a manifest its validator refuses")
{
    namespace fs = std::filesystem;
    auto& reg = BlockRegistry::instance();
    const auto suffix = std::chrono::steady_clock::now().time_since_epoch().count();
    const fs::path tempRoot
        = fs::current_path() / "temp" / ("nflow_registry_validator_" + std::to_string(suffix));
    fs::create_directories(tempRoot / "accepted");
    fs::create_directories(tempRoot / "rejected");
    std::ofstream(tempRoot / "accepted" / "library.json")
        << R"({"id":"custom.accepted","format":"nflow-3","blocks":[]})";
    std::ofstream(tempRoot / "rejected" / "library.json")
        << R"({"id":"custom.rejected","format":"nflow-3","blocks":[]})";

    reg.setManifestValidator(&refuseRejectedLibrary);
    reg.setSearchPaths({ tempRoot.string() });
    REQUIRE(reg.discoveredManifests().size() == 1);
    CHECK(nlohmann::json::parse(reg.discoveredManifests().front()).value("id", "")
        == "custom.accepted");
    REQUIRE(reg.discoveryMessages().size() == 1);
    const std::string message = reg.discoveryMessages().front();
    CHECK(message.rfind("Library ignored: custom.rejected", 0) == 0);
    CHECK(message.find("/blocks/0: first problem; /blocks/1: second problem") != std::string::npos);

    // Without a validator, every manifest of the current format loads.
    reg.setManifestValidator(nullptr);
    reg.setSearchPaths({ tempRoot.string() });
    CHECK(reg.discoveredManifests().size() == 2);
    CHECK(reg.discoveryMessages().empty());

    reg.setSearchPaths({});
    fs::remove_all(tempRoot);
}
//=============================================================================
