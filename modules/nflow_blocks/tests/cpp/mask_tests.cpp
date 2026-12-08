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
#include "NFlowMask.hpp"
//=============================================================================
using json = nlohmann::json;
//=============================================================================
static json
editParameter(const std::string& name, json value)
{
    return json { { "name", name }, { "prompt", name }, { "type", "edit" }, { "evaluate", true },
        { "tunable", true }, { "value", std::move(value) } };
}
//=============================================================================
TEST_CASE("maskValues reads the evaluated edit parameters with a numeric value")
{
    json params = { { "mask",
        { { "parameters",
            json::array({ editParameter("K", 2.5), editParameter("T", " 4 "),
                editParameter("E", "a + 1") }) } } } };
    const auto values = nflow::maskValues(params);
    REQUIRE(values.size() == 2);
    CHECK(values[0].first == "K");
    CHECK(values[0].second == 2.5);
    CHECK(values[1].first == "T");
    CHECK(values[1].second == 4.0);
    CHECK(nflow::maskValues(json::object()).empty());
}
//=============================================================================
TEST_CASE("maskUnsupported names the first feature this version does not run")
{
    json ok = { { "mask", { { "parameters", json::array({ editParameter("K", 1) }) } } } };
    CHECK(nflow::maskUnsupported(ok, "s").empty());
    CHECK(nflow::maskUnsupported(json::object(), "s").empty());

    json popup = ok;
    popup["mask"]["parameters"][0]["type"] = "popup";
    CHECK(nflow::maskUnsupported(popup, "s").find("maskFeatureUnsupported") == 0);
    CHECK(nflow::maskUnsupported(popup, "s").find("'popup'") != std::string::npos);

    json notEvaluated = ok;
    notEvaluated["mask"]["parameters"][0]["evaluate"] = false;
    CHECK(nflow::maskUnsupported(notEvaluated, "s").find("not evaluated") != std::string::npos);

    json text = ok;
    text["mask"]["parameters"][0]["value"] = "a + 1";
    CHECK(nflow::maskUnsupported(text, "s").find("not a number") != std::string::npos);

    json init = ok;
    init["mask"]["initialization"] = "K = 2;";
    CHECK(nflow::maskUnsupported(init, "s").find("initialization") != std::string::npos);

    json display = ok;
    display["mask"]["display"] = "disp('K')";
    CHECK(nflow::maskUnsupported(display, "Sub/s").find("'Sub/s'") != std::string::npos);
}
//=============================================================================
TEST_CASE("makeEditMask gives one evaluated edit parameter per value")
{
    const json mask = nflow::makeEditMask(json { { "K", 3 } });
    REQUIRE(mask["parameters"].size() == 1);
    CHECK(mask["parameters"][0]["name"] == "K");
    CHECK(mask["parameters"][0]["type"] == "edit");
    CHECK(mask["parameters"][0]["evaluate"] == true);
    CHECK(mask["parameters"][0]["value"] == 3);
    const json params = { { "mask", mask } };
    CHECK(nflow::maskUnsupported(params, "m").empty());
}
//=============================================================================
