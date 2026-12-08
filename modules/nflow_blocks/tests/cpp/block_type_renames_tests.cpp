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
#include "BlockRegistry.hpp"
#include "BlockTypeRenames.hpp"
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::renamedBlockType;
using Nelson::NFlow::renamedBlockTypeMessage;
//=============================================================================
TEST_CASE("an old block type name gives the new one")
{
    CHECK(renamedBlockType("gain") == "Gain");
    CHECK(renamedBlockType("zoh") == "ZeroOrderHold");
    CHECK(renamedBlockType("dashboardKnob") == "Knob");
    CHECK(
        renamedBlockTypeMessage("hysteresis") == "Block type 'hysteresis' was renamed to 'Relay'.");
    CHECK(renamedBlockTypeMessage("and")
        == "Block type 'and' was merged into 'Logic' (Operator = 'AND').");
}
//=============================================================================
TEST_CASE("a current block type name is not an old one")
{
    CHECK(renamedBlockType("Gain").empty());
    CHECK(renamedBlockType("fmu").empty());
    CHECK(renamedBlockTypeMessage("").empty());
}
//=============================================================================
TEST_CASE("no old block type name is still registered")
{
    // No aliases: once renamed, the old name is not a runtime handler.
    ensureHandlersRegistered();
    for (const char* old : { "gain", "sum", "mult", "zoh", "integrator", "scope", "sine" }) {
        CHECK(!BlockRegistry::instance().getHandler(old));
    }
}
//=============================================================================
