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
#include "BlockTypeRenames.hpp"
#include "NFlowPortBlocks.hpp"
//=============================================================================
using json = nlohmann::json;
//=============================================================================
static json
portBlock(const std::string& id, const std::string& type, json params)
{
    return json { { "id", id }, { "type", type }, { "params", std::move(params) } };
}
//=============================================================================
TEST_CASE("the ports of a level follow the Port of their Inport / Outport blocks")
{
    json level = { { "blocks",
        json::array({ portBlock("a", "Inport", { { "Port", 2 } }),
            portBlock("g", "Goto", { { "GotoTag", "A" } }),
            portBlock("b", "Inport", { { "Port", 1 }, { "name", "first" } }),
            portBlock("c", "Inport", json::object()),
            portBlock("y", "Outport", { { "Port", 1 } }) }) } };
    const auto inputs = nflow::portBlocks(level, true);
    REQUIRE(inputs.size() == 3);
    CHECK(inputs[0].id == "b");
    CHECK(inputs[0].name == "first");
    CHECK(inputs[1].id == "a");
    CHECK(inputs[1].name == "a");
    CHECK(inputs[2].id == "c"); // no Port: after the numbered ones
    const auto outputs = nflow::portBlocks(level, false);
    REQUIRE(outputs.size() == 1);
    CHECK(outputs[0].id == "y");
    CHECK(nflow::checkPortNumbers(level, true, "").empty());
}
//=============================================================================
TEST_CASE("Port numbers of one level are integers from 1, each used once")
{
    json dup = { { "blocks",
        json::array({ portBlock("a", "Outport", { { "Port", 1 } }),
            portBlock("b", "Outport", { { "Port", 1 } }) }) } };
    CHECK(nflow::checkPortNumbers(dup, false, " of the subsystem 's'")
        == "duplicatePortNumber: the port blocks 'a' and 'b' of the subsystem 's' both have "
           "Port 1");
    json bad = { { "blocks", json::array({ portBlock("a", "Inport", { { "Port", 0 } }) }) } };
    CHECK(nflow::checkPortNumbers(bad, true, "").rfind("invalidPortNumber", 0) == 0);
    // Inport and Outport numbers are independent.
    json both = { { "blocks",
        json::array({ portBlock("a", "Inport", { { "Port", 1 } }),
            portBlock("b", "Outport", { { "Port", 1 } }) }) } };
    CHECK(nflow::checkPortNumbers(both, true, "").empty());
    CHECK(nflow::checkPortNumbers(both, false, "").empty());
}
//=============================================================================
TEST_CASE("orderPortSlots orders the port blocks within their own slots")
{
    std::vector<json> blocks = { portBlock("o2", "Outport", { { "Port", 2 } }),
        portBlock("g", "Goto", { { "GotoTag", "A" } }),
        portBlock("o1", "Outport", { { "Port", 1 } }) };
    nflow::orderPortSlots(blocks);
    CHECK(blocks[0]["id"] == "o1");
    CHECK(blocks[1]["id"] == "g");
    CHECK(blocks[2]["id"] == "o2");
}
//=============================================================================
TEST_CASE("the former label blocks name their two replacements")
{
    CHECK(Nelson::NFlow::renamedBlockType("labelSource") == "From");
    CHECK(Nelson::NFlow::renamedBlockTypeMessage("labelSink")
        == "Block type 'labelSink' was replaced by 'Goto', or by 'Outport' for a port of its "
           "level.");
}
//=============================================================================
