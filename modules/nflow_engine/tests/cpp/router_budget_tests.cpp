//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Time budget of a routing pass: a wire that cannot be routed must not take the time of the
// wires routed after it. Same cases as router.budget.spec.ts.
//=============================================================================
#include "doctest.h"
#include "RouterPathfinder.hpp"
#include "RouterTypes.hpp"
#include <chrono>
#include <string>
#include <vector>
//=============================================================================
using namespace Nelson::NFlow;
//=============================================================================
namespace {
//=============================================================================
CostOpts
budgetOpts(bool deterministic, int maxTimeMs)
{
    CostOpts opts;
    opts.deterministic = deterministic;
    opts.maxTimeMs = maxTimeMs;
    opts.incremental = false;
    opts.fullOptimize = true;
    opts.nearObstaclePenalty1 = 2.0;
    opts.nearObstaclePenalty2 = 0.0;
    opts.nearWirePenalty1 = 3.0;
    opts.nearWirePenalty2 = 1.0;
    return opts;
}
//=============================================================================
RouterNode
makeNode(const std::string& id, int x, int y, const std::string& dir)
{
    RouterNode n;
    n.id = id;
    n.x = x;
    n.y = y;
    n.dir = dir;
    return n;
}
//=============================================================================
RouterConnInput
makeConn(const std::string& from, const std::string& to, const std::string& key)
{
    RouterConnInput c;
    c.from = from;
    c.to = to;
    c.key = key;
    return c;
}
//=============================================================================
RObstacle
makeObstacle(int x0, int y0, int x1, int y1, const std::string& owner)
{
    RObstacle o;
    o.x0 = x0;
    o.y0 = y0;
    o.x1 = x1;
    o.y1 = y1;
    o.owner = owner;
    return o;
}
//=============================================================================
// The input port of block b faces left at (20, 10) and the cell in front of it is walled in by a
// foreign block. The wire c -> d is shorter, hence routed after the sealed one.
ComputeWireRoutesParams
sealedParams(const CostOpts& opts, bool wallGap)
{
    ComputeWireRoutesParams params;
    params.nodes = { makeNode("a:out:0", 0, 10, "right"), makeNode("b:in:0", 20, 10, "left"),
        makeNode("c:out:0", 0, 20, "right"), makeNode("d:in:0", 10, 20, "left") };
    params.connections
        = { makeConn("a:out:0", "b:in:0", "sealed"), makeConn("c:out:0", "d:in:0", "free") };
    params.obstacles = { makeObstacle(20, 8, 24, 12, "b"), makeObstacle(18, 9, 18, 11, "wall"),
        makeObstacle(19, 11, 19, 11, "wall"),
        // Far block: makes the routing bounds some 550 000 cells wide.
        makeObstacle(700, 700, 701, 701, "far") };
    if (!wallGap) {
        params.obstacles.push_back(makeObstacle(19, 9, 19, 9, "wall"));
    }
    params.opts = opts;
    return params;
}
//=============================================================================
// A row of independent short wires.
ComputeWireRoutesParams
rowParams(const CostOpts& opts)
{
    ComputeWireRoutesParams params;
    for (int i = 0; i < 30; ++i) {
        std::string n = std::to_string(i);
        params.nodes.push_back(makeNode("s" + n + ":out:0", 0, i * 6, "right"));
        params.nodes.push_back(makeNode("t" + n + ":in:0", 30, i * 6 + 2, "left"));
        params.connections.push_back(makeConn("s" + n + ":out:0", "t" + n + ":in:0", "w" + n));
    }
    params.opts = opts;
    return params;
}
//=============================================================================
} // namespace
//=============================================================================
TEST_CASE("router budget: a sealed port fails at once and leaves the other wires their time")
{
    auto start = std::chrono::steady_clock::now();
    auto res = computeWireRoutes(sealedParams(budgetOpts(false, 4000), false));
    auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::steady_clock::now() - start)
                  .count();
    CHECK(res.wires.count("sealed") == 0);
    REQUIRE(res.failures.size() == 1);
    CHECK(res.failures[0].key == "sealed");
    CHECK(res.failures[0].reason == "no_path");
    REQUIRE(res.wires.count("free") == 1);
    const auto& free = res.wires.at("free").points;
    REQUIRE(free.size() >= 2);
    CHECK(free.front().x == 0);
    CHECK(free.back().x == 10);
    // A search of the whole bounds would take the budget; the check takes none.
    CHECK(ms < 2000);
}
//=============================================================================
TEST_CASE("router budget: a sealed port is reported the same way without a clock")
{
    auto res = computeWireRoutes(sealedParams(budgetOpts(true, 4000), false));
    REQUIRE(res.failures.size() == 1);
    CHECK(res.failures[0].key == "sealed");
    CHECK(res.failures[0].reason == "no_path");
    REQUIRE(res.wires.count("free") == 1);
    CHECK(res.wires.at("free").points.size() == 11);
}
//=============================================================================
TEST_CASE("router budget: the port is routed once its wall has a gap")
{
    auto res = computeWireRoutes(sealedParams(budgetOpts(true, 4000), true));
    CHECK(res.failures.empty());
    REQUIRE(res.wires.count("sealed") == 1);
    bool throughGap = false;
    for (const auto& p : res.wires.at("sealed").points) {
        throughGap = throughGap || (p.x == 19 && p.y == 9);
    }
    // The only way in is from above the port.
    CHECK(throughGap);
}
//=============================================================================
TEST_CASE("router budget: every wire left without time is a timeout failure")
{
    auto res = computeWireRoutes(rowParams(budgetOpts(false, 0)));
    CHECK(res.wires.size() + res.failures.size() == 30);
    CHECK(!res.failures.empty());
    for (const auto& failure : res.failures) {
        CHECK(failure.reason == "timeout");
    }
}
//=============================================================================
TEST_CASE("router budget: an ample budget routes all the wires")
{
    auto res = computeWireRoutes(rowParams(budgetOpts(false, 4000)));
    CHECK(res.failures.empty());
    CHECK(res.wires.size() == 30);
}
//=============================================================================
TEST_CASE("router budget: routes are the same with a clock as without")
{
    auto timed = computeWireRoutes(rowParams(budgetOpts(false, 4000)));
    auto untimed = computeWireRoutes(rowParams(budgetOpts(true, 4000)));
    REQUIRE(timed.wires.size() == untimed.wires.size());
    for (const auto& [key, wire] : untimed.wires) {
        REQUIRE(timed.wires.count(key) == 1);
        const auto& a = timed.wires.at(key).points;
        const auto& b = wire.points;
        REQUIRE(a.size() == b.size());
        for (size_t i = 0; i < a.size(); ++i) {
            CHECK(a[i].x == b[i].x);
            CHECK(a[i].y == b[i].y);
        }
    }
}
//=============================================================================
