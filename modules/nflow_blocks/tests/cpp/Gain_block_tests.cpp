//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Gain with a vector gain: the output width rule (element-wise K.*u with
// scalar expansion on either side), the refused width mismatch and matrix
// gain, the gain given as an expression text, and the handler guard that
// never reads K(1) for a vector gain.
//=============================================================================
#include "test_helpers.hpp"
#include "math/math_blocks.hpp"
#include <string>
#include <vector>
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::buildSignalLayout;
using Nelson::NFlow::PortSig;
using Nelson::NFlow::SignalConn;
using Nelson::NFlow::SignalLayout;
using Nelson::NFlow::SigType;
using Nelson::NFlow::ValMap;
//=============================================================================
namespace {
//=============================================================================
// Constant (Value) -> Gain (Gain), laid out by buildSignalLayout.
SignalLayout
gainLayout(const json& value, const json& gain, PortSig& gainOut, const ValMap& vars = ValMap())
{
    std::vector<Block> blocks(2);
    blocks[0].id = "c";
    blocks[0].nid = 0;
    blocks[0].type = "Constant";
    blocks[0].inputs = 0;
    blocks[0].outputs = 1;
    asJson(blocks[0].params) = json { { nflow::kValue, value } };
    blocks[1].id = "g";
    blocks[1].nid = 1;
    blocks[1].type = "Gain";
    blocks[1].inputs = 1;
    blocks[1].outputs = 1;
    asJson(blocks[1].params) = json { { nflow::kGain, gain } };
    std::vector<SignalConn> conns { SignalConn { 0, 0, 1, 0 } };
    std::unordered_map<std::string, std::string> labelSinks;
    std::unordered_map<std::string, BlockId> nameToId { { "c", 0 }, { "g", 1 } };
    SignalLayout l = buildSignalLayout(blocks, conns, labelSinks, nameToId, vars, nullptr);
    if (l.ok) {
        gainOut = l.sigs[l.portBase[1]];
    }
    return l;
}
//=============================================================================
} // namespace
//=============================================================================
TEST_CASE("Gain: a vector gain widens a scalar input")
{
    ensureHandlersRegistered();
    PortSig out;
    SignalLayout l = gainLayout(2.0, json::array({ 1.0, -1.0 }), out);
    REQUIRE(l.ok);
    CHECK(out.width() == 2);
    CHECK(out.type == SigType::Double);
}
//=============================================================================
TEST_CASE("Gain: equal widths and a scalar gain keep the input width")
{
    ensureHandlersRegistered();
    PortSig out;
    REQUIRE(gainLayout(json::array({ 2.0, 3.0 }), json::array({ 1.0, -1.0 }), out).ok);
    CHECK(out.width() == 2);
    REQUIRE(gainLayout(json::array({ 2.0, 3.0 }), 5.0, out).ok);
    CHECK(out.width() == 2);
    REQUIRE(gainLayout(2.0, 5.0, out).ok);
    CHECK(out.width() == 1);
}
//=============================================================================
TEST_CASE("Gain: an expression text gain is read as the vector it denotes")
{
    ensureHandlersRegistered();
    PortSig out;
    REQUIRE(gainLayout(2.0, "[1 -1 4]", out).ok);
    CHECK(out.width() == 3);
    // A nested one-row literal is a vector too.
    REQUIRE(gainLayout(2.0, json::array({ json::array({ 1.0, -1.0 }) }), out).ok);
    CHECK(out.width() == 2);
    // A one-element bracket form stays a scalar gain.
    REQUIRE(gainLayout(json::array({ 2.0, 3.0 }), "[5]", out).ok);
    CHECK(out.width() == 2);
}
//=============================================================================
TEST_CASE("Gain: unequal widths are refused, naming the block and both sizes")
{
    ensureHandlersRegistered();
    PortSig out;
    SignalLayout l = gainLayout(json::array({ 2.0, 3.0 }), json::array({ 1.0, -1.0, 4.0 }), out);
    REQUIRE_FALSE(l.ok);
    CHECK(l.error.find("'g'") != std::string::npos);
    CHECK(l.error.find("3 elements") != std::string::npos);
    CHECK(l.error.find("2 elements") != std::string::npos);
}
//=============================================================================
TEST_CASE("Gain: a matrix gain is refused")
{
    ensureHandlersRegistered();
    PortSig out;
    SignalLayout l = gainLayout(2.0, "[1 2; 3 4]", out);
    REQUIRE_FALSE(l.ok);
    CHECK(l.error.find("matrix") != std::string::npos);
    l = gainLayout(2.0, json::array({ json::array({ 1.0, 2.0 }), json::array({ 3.0, 4.0 }) }), out);
    REQUIRE_FALSE(l.ok);
}
//=============================================================================
TEST_CASE("Gain: gainParameterValues keeps the scalar reading and unity default")
{
    std::vector<double> k;
    std::string err;
    Block b;
    b.id = "g";
    b.type = "Gain";
    asJson(b.params) = json::object();
    REQUIRE(Nelson::NFlow::gainParameterValues(b, ValMap(), k, err));
    REQUIRE(k.size() == 1);
    CHECK(k[0] == 1.0);
    asJson(b.params) = json { { nflow::kGain, "2 * a" } };
    REQUIRE(Nelson::NFlow::gainParameterValues(b, ValMap { { "a", 1.5 } }, k, err));
    REQUIRE(k.size() == 1);
    CHECK(k[0] == 3.0);
    asJson(b.params) = json { { nflow::kGain, "a * [1 -2]" } };
    REQUIRE(Nelson::NFlow::gainParameterValues(b, ValMap { { "a", 1.5 } }, k, err));
    REQUIRE(k.size() == 2);
    CHECK(k[0] == 1.5);
    CHECK(k[1] == -3.0);
}
//=============================================================================
TEST_CASE("Gain: scalar handler path is unchanged; a vector gain never reads K(1)")
{
    ensureHandlersRegistered();
    {
        Harness h;
        auto g = h.addBlock("g", "Gain", 1, 1, json { { nflow::kGain, "[3]" } });
        h.connect(h.addInput(2.5), g, 0);
        h.run(g, Phase::ALGEBRAIC);
        checkClose(h.output(g), 7.5);
        CHECK_FALSE(h.diagnostics.aborted());
    }
    {
        // No layout widened the port: the vector gain cannot be applied to a
        // width-1 output, which is reported instead of using K(1).
        Harness h;
        auto g
            = h.addBlock("g", "Gain", 1, 1, json { { nflow::kGain, json::array({ 1.0, -1.0 }) } });
        h.connect(h.addInput(2.0), g, 0);
        h.run(g, Phase::ALGEBRAIC);
        CHECK(h.diagnostics.aborted());
    }
}
//=============================================================================
