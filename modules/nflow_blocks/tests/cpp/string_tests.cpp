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
#include "SimEngineStrings.hpp"
#include "string/string_blocks.hpp"
#include "FormatNumber.hpp"
#include <cmath>
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::internString;
using Nelson::NFlow::Phase;
using Nelson::NFlow::SigType;
using Nelson::NFlow::stringOf;
using Nelson::NFlow::StringTableScope;
//=============================================================================
TEST_CASE("string table interns texts")
{
    StringTableScope scope;
    CHECK(internString("") == 0.0);
    const double a = internString("alpha");
    const double b = internString("beta");
    CHECK(a >= 1.0);
    CHECK(b != a);
    CHECK(internString("alpha") == a);
    CHECK(stringOf(a) == "alpha");
    CHECK(stringOf(b) == "beta");
    CHECK(stringOf(0.0).empty());
    CHECK(stringOf(-3.0).empty());
    CHECK(stringOf(std::nan("")).empty());
    CHECK(stringOf(1e9).empty());
}
//=============================================================================
TEST_CASE("string table is cleared by the first run scope")
{
    double id = 0.0;
    {
        StringTableScope scope;
        id = internString("first run");
        {
            // A nested scope keeps the texts of the active run.
            StringTableScope inner;
            CHECK(stringOf(id) == "first run");
        }
        CHECK(stringOf(id) == "first run");
    }
    StringTableScope next;
    CHECK(Nelson::NFlow::stringTableSize() == 1);
    CHECK(stringOf(id).empty());
}
//=============================================================================
TEST_CASE("string signal type")
{
    CHECK(std::string(Nelson::NFlow::sigTypeName(SigType::String)) == "string");
    CHECK(Nelson::NFlow::sigTypeIsString(SigType::String));
    CHECK_FALSE(Nelson::NFlow::sigTypeIsString(SigType::Double));
    // An interned id is never rounded or saturated.
    CHECK(Nelson::NFlow::quantizeToType(7.0, SigType::String) == 7.0);
}
//=============================================================================
TEST_CASE("formatNumberWithUserFormat accepts one numeric conversion")
{
    std::string s;
    REQUIRE(Nelson::formatNumberWithUserFormat("%g", 2.5, s));
    CHECK(s == "2.5");
    REQUIRE(Nelson::formatNumberWithUserFormat("v=%.3f V", 1.0, s));
    CHECK(s == "v=1.000 V");
    REQUIRE(Nelson::formatNumberWithUserFormat("%05d", 42.4, s));
    CHECK(s == "00042");
    REQUIRE(Nelson::formatNumberWithUserFormat("0x%X", 255.0, s));
    CHECK(s == "0xFF");
    REQUIRE(Nelson::formatNumberWithUserFormat("100%% %d", 7.0, s));
    CHECK(s == "100% 7");
    REQUIRE(Nelson::formatNumberWithUserFormat("%u", -3.0, s));
    CHECK(s == "-3");
    CHECK_FALSE(Nelson::formatNumberWithUserFormat("%s", 1.0, s));
    CHECK_FALSE(Nelson::formatNumberWithUserFormat("%d %d", 1.0, s));
    CHECK_FALSE(Nelson::formatNumberWithUserFormat("no conversion", 1.0, s));
}
//=============================================================================
TEST_CASE("string block handlers")
{
    StringTableScope scope;
    {
        auto h = oneBlock("stringConstant", { { "String", "Hello" } });
        h.run(0, Phase::OUTPUT);
        CHECK(stringOf(h.output(0)) == "Hello");
    }
    {
        auto h = oneBlock("stringConstant", { { "String", "'quoted'" } });
        h.run(0, Phase::OUTPUT);
        CHECK(stringOf(h.output(0)) == "quoted");
    }
    {
        Harness h;
        BlockId a = h.addInput(internString("ab"));
        BlockId b = h.addInput(internString("cd"));
        BlockId c = h.addBlock("c", "stringConcatenate", 2, 1, json::object());
        h.connect(a, c, 0);
        h.connect(b, c, 1);
        h.run(c, Phase::ALGEBRAIC);
        CHECK(stringOf(h.output(c)) == "abcd");
    }
    {
        Harness h;
        BlockId a = h.addInput(internString("NFlow"));
        BlockId b = h.addInput(internString("nflow"));
        BlockId c = h.addBlock("c", "stringCompare", 2, 1, json { { "CaseSensitive", true } });
        BlockId d = h.addBlock("d", "stringCompare", 2, 1, json { { "CaseSensitive", false } });
        h.connect(a, c, 0);
        h.connect(b, c, 1);
        h.connect(a, d, 0);
        h.connect(b, d, 1);
        h.run(c, Phase::ALGEBRAIC);
        h.run(d, Phase::ALGEBRAIC);
        CHECK(h.output(c) == 0.0);
        CHECK(h.output(d) == 1.0);
    }
    {
        Harness h;
        BlockId a = h.addInput(internString("hello"));
        BlockId l = h.addBlock("l", "stringLength", 1, 1, json::object());
        BlockId n = h.addBlock("n", "stringToDouble", 1, 1, json::object());
        h.connect(a, l, 0);
        h.connect(a, n, 0);
        h.run(l, Phase::ALGEBRAIC);
        h.run(n, Phase::ALGEBRAIC);
        CHECK(h.output(l) == 5.0);
        CHECK(std::isnan(h.output(n)));
    }
    {
        Harness h;
        BlockId a = h.addInput(internString(" -1.25e2 "));
        BlockId n = h.addBlock("n", "stringToDouble", 1, 1, json::object());
        h.connect(a, n, 0);
        h.run(n, Phase::ALGEBRAIC);
        checkClose(h.output(n), -125.0);
    }
    {
        Harness h;
        BlockId a = h.addInput(0.125);
        BlockId t = h.addBlock("t", "toString", 1, 1, json { { "Format", "%.1e" } });
        h.connect(a, t, 0);
        h.run(t, Phase::ALGEBRAIC);
        CHECK(stringOf(h.output(t)) == "1.2e-01");
    }
}
//=============================================================================
