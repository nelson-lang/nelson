//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define DOCTEST_CONFIG_IMPLEMENT_WITH_MAIN
#include "doctest.h"
#include "NFlowBlockCatalog.hpp"
#include "NFlowFormatMigration.hpp"
#include "NFlowModelDocument.hpp"
#include "NFlowModelRegistry.hpp"
#include <string>
//=============================================================================
using namespace Nelson::NFlow;
//=============================================================================
// The libraries directory is passed at configure time so the catalog can be
// loaded without the module-path machinery.
#ifndef NFLOW_LIBRARIES_DIR
#define NFLOW_LIBRARIES_DIR ""
#endif
static void
loadCatalog()
{
    NFlowBlockCatalog::instance().clear();
    std::string dir = NFLOW_LIBRARIES_DIR;
    std::wstring wdir(dir.begin(), dir.end());
    NFlowBlockCatalog::instance().loadManifestDirectory(wdir);
}
//=============================================================================
TEST_CASE("catalog resolves the built-in block types and source forms")
{
    loadCatalog();
    auto& cat = NFlowBlockCatalog::instance();
    CHECK(cat.hasType("Gain"));
    CHECK(cat.hasType("Sin"));
    CHECK(cat.hasType("Scope"));

    std::string t;
    bool amb = false;
    CHECK(cat.resolveType("Gain", t, amb));
    CHECK(t == "Gain");
    CHECK(cat.resolveType("nflow/math/Gain", t, amb));
    CHECK(t == "Gain");
    CHECK(cat.resolveType("nflow.builtin.math.Gain", t, amb));
    CHECK(t == "Gain");
    CHECK_FALSE(cat.resolveType("does_not_exist", t, amb));

    const BlockCatalogEntry* gain = cat.find("Gain");
    REQUIRE(gain != nullptr);
    CHECK(gain->inputCount == 1);
    CHECK(gain->outputCount == 1);
    CHECK(gain->defaultParams.contains("Gain"));
}
//=============================================================================
TEST_CASE("document builds the target diagram and round-trips")
{
    loadCatalog();
    NFlowModelDocument doc("demo");
    std::string name, err;

    REQUIRE(doc.addBlock("nflow/source/Sin", "Sine", false, name, err));
    CHECK(name == "Sine");
    REQUIRE(doc.addBlock("nflow/math/Gain", "Gain", false, name, err));
    REQUIRE(doc.addBlock("nflow/sink/Scope", "Scope", false, name, err));

    REQUIRE(doc.setBlockParam("Gain", "Gain", "2", err));
    std::string v;
    REQUIRE(doc.getBlockParam("Gain", "Gain", v, err));
    CHECK(v == "2");

    REQUIRE(doc.addLine("Sine", 1, "Gain", 1, true, err));
    REQUIRE(doc.addLine("Gain", 1, "Scope", 1, true, err));

    REQUIRE(doc.setModelParam("StopTime", "10", err));
    REQUIRE(doc.getModelParam("StopTime", v, err));
    CHECK(v == "10");

    std::string text = doc.toJsonString();
    NFlowModelDocument copy("demo");
    REQUIRE(NFlowModelDocument::fromJsonString(text, "demo", copy, err));
    CHECK(copy.hasBlock("Sine"));
    CHECK(copy.hasBlock("Gain"));
    CHECK(copy.hasBlock("Scope"));
    REQUIRE(copy.getBlockParam("Gain", "Gain", v, err));
    CHECK(v == "2");
}
//=============================================================================
TEST_CASE("only the nflow-3 format is read; a document without format is nflow-3")
{
    NFlowModelDocument doc("m");
    std::string err;
    // The development formats are refused, with a message naming the format.
    for (const char* retired : { "nflow-1", "nflow-2", "nblock-1" }) {
        const std::string text = std::string(R"({"format":")") + retired
            + R"(","blocks":[{"id":"s","type":"sine","params":{"Frequency":1}}],"connections":[]})";
        err.clear();
        CHECK_FALSE(NFlowModelDocument::fromJsonString(text, "m", doc, err));
        CHECK(err
            == std::string("Format '") + retired
                + "' is no longer read: NFlow reads nflow-3 files.");
    }
    err.clear();
    CHECK_FALSE(NFlowModelDocument::fromJsonString(
        R"({"format":"nflow-99","blocks":[],"connections":[]})", "m", doc, err));
    CHECK(err.find("newer version") != std::string::npos);
    err.clear();
    CHECK_FALSE(NFlowModelDocument::fromJsonString(
        R"({"format":"nblock-2","blocks":[],"connections":[]})", "m", doc, err));
    CHECK(err.find("reusable block") != std::string::npos);
    // nflow-3 values are read as they are: the sine Frequency is in rad/s.
    NFlowModelDocument v3doc("m3");
    REQUIRE(NFlowModelDocument::fromJsonString(
        R"({"format":"nflow-3","blocks":[{"id":"s","type":"Sin","params":{"Frequency":3}}],"connections":[]})",
        "m3", v3doc, err));
    CHECK(
        v3doc.diagram()["blocks"][0]["params"]["Frequency"].get<double>() == doctest::Approx(3.0));
    // A document without format is an nflow-3 document, left as it is.
    NFlowModelDocument noFormat("m2");
    REQUIRE(NFlowModelDocument::fromJsonString(
        R"({"blocks":[{"id":"s","type":"Sin","params":{"Frequency":1}}],"connections":[]})", "m2",
        noFormat, err));
    CHECK(noFormat.diagram()["format"] == "nflow-3");
    CHECK(noFormat.diagram()["blocks"][0]["params"]["Frequency"].get<double>()
        == doctest::Approx(1.0));
    // replaceDiagram refuses a retired format too.
    err.clear();
    CHECK_FALSE(noFormat.replaceDiagram(
        nlohmann::json::parse(R"({"format":"nflow-2","blocks":[],"connections":[]})"),
        ChangeOrigin::Script, err));
    CHECK(err.find("no longer read") != std::string::npos);
}
//=============================================================================
TEST_CASE("migrateDiagram is the single format entry point")
{
    std::string err;
    nlohmann::json current = nlohmann::json::parse(R"({"format":"nflow-3","blocks":[]})");
    CHECK(migrateDiagram(current, err));
    CHECK(current["format"] == "nflow-3");
    nlohmann::json none = nlohmann::json::parse(R"({"blocks":[]})");
    CHECK(migrateDiagram(none, err));
    CHECK_FALSE(none.contains("format"));
    nlohmann::json retired = nlohmann::json::parse(R"({"format":"nflow-2","blocks":[]})");
    std::string format;
    CHECK(diagramFormatRefusal(retired, format) == DiagramFormatRefusal::Retired);
    CHECK(format == "nflow-2");
    CHECK_FALSE(migrateDiagram(retired, err));
    CHECK(retired["format"] == "nflow-2");
    nlohmann::json numeric = nlohmann::json::parse(R"({"format":3,"blocks":[]})");
    CHECK(diagramFormatRefusal(numeric, format) == DiagramFormatRefusal::Unknown);
    CHECK(format == "3");
}
//=============================================================================
TEST_CASE("document validates connections and rename rewires")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err;
    doc.addBlock("Gain", "A", false, name, err);
    doc.addBlock("Gain", "B", false, name, err);
    doc.addBlock("Gain", "C", false, name, err);

    REQUIRE(doc.addLine("A", 1, "B", 1, true, err));
    // Input already occupied.
    CHECK_FALSE(doc.addLine("C", 1, "B", 1, true, err));
    // Duplicate.
    CHECK_FALSE(doc.addLine("A", 1, "B", 1, true, err));
    // Fan-out from a single output is allowed.
    REQUIRE(doc.addLine("A", 1, "C", 1, true, err));

    REQUIRE(doc.renameBlock("A", "Source", err));
    CHECK_FALSE(doc.hasBlock("A"));
    CHECK(doc.hasBlock("Source"));
    const auto& conns = doc.diagram()["connections"];
    bool rewired = false;
    for (const auto& c : conns) {
        if (c.value("from", std::string()) == "Source") {
            rewired = true;
        }
    }
    CHECK(rewired);

    // Delete cascades to connections.
    REQUIRE(doc.deleteBlock("Source", err));
    CHECK(doc.diagram()["connections"].empty());
}
//=============================================================================
TEST_CASE("an old block type name in addBlock gives the new name")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err;
    CHECK_FALSE(doc.addBlock("gain", "G", false, name, err));
    CHECK(err.find("Block type 'gain' was renamed to 'Gain'.") != std::string::npos);
    CHECK_FALSE(doc.addBlock("nflow/math/gain", "G", false, name, err));
    CHECK(err.find("'Gain'") != std::string::npos);
    REQUIRE(doc.addBlock("nflow/math/Gain", "G", false, name, err));
}
//=============================================================================
TEST_CASE("MakeNameUnique and connectBlocks")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err;
    REQUIRE(doc.addBlock("Gain", "Gain", false, name, err));
    CHECK(name == "Gain");
    REQUIRE(doc.addBlock("Gain", "Gain", true, name, err));
    CHECK(name == "Gain1");
    CHECK_FALSE(doc.addBlock("Gain", "Gain", false, name, err));

    doc.addBlock("Sin", "Src", false, name, err);
    REQUIRE(doc.connectBlocks("Src", "Gain", err));
    // Second connectBlocks to the same one-input block fails (no free input).
    doc.addBlock("Sin", "Src2", false, name, err);
    CHECK_FALSE(doc.connectBlocks("Src2", "Gain", err));
}
//=============================================================================
TEST_CASE("document tracks revision and change origin; replaceDiagram is atomic")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err;

    // Fresh document: no revision yet, origin is Load, not dirty.
    CHECK(doc.revision() == 0);
    CHECK(doc.lastOrigin() == ChangeOrigin::Load);
    CHECK_FALSE(doc.dirty());

    // Each scripted mutation bumps the revision and records the Script origin.
    REQUIRE(doc.addBlock("Gain", "G", false, name, err));
    std::uint64_t r1 = doc.revision();
    CHECK(r1 > 0);
    CHECK(doc.lastOrigin() == ChangeOrigin::Script);
    CHECK(doc.dirty());

    REQUIRE(doc.setBlockParam("G", "Gain", "3", err));
    std::uint64_t r2 = doc.revision();
    CHECK(r2 > r1);

    // Build an edited diagram (as the GUI would): current snapshot + one block,
    // with a different payload name to prove identity is document-owned.
    NFlowModelDocument builder("m");
    REQUIRE(NFlowModelDocument::fromJsonString(doc.toJsonString(), "m", builder, err));
    REQUIRE(builder.addBlock("Sin", "S", false, name, err));
    nlohmann::json edited = builder.diagram();
    edited["name"] = "payload_name_should_be_ignored";

    // A GUI commit replaces the whole diagram, records the Gui origin, keeps the
    // document identity and bumps the revision.
    REQUIRE(doc.replaceDiagram(edited, ChangeOrigin::Gui, err));
    CHECK(doc.revision() > r2);
    CHECK(doc.lastOrigin() == ChangeOrigin::Gui);
    CHECK(doc.hasBlock("G"));
    CHECK(doc.hasBlock("S"));
    CHECK(doc.name() == "m");
    std::string nm;
    REQUIRE(doc.getModelParam("Name", nm, err));
    CHECK(nm == "m");

    // A malformed payload is rejected without touching the current diagram.
    std::uint64_t rBefore = doc.revision();
    CHECK_FALSE(doc.replaceDiagram(nlohmann::json::array(), ChangeOrigin::Gui, err));
    CHECK(doc.revision() == rBefore);
    CHECK(doc.hasBlock("S"));
}
//=============================================================================
TEST_CASE("document change listener fires on every mutation with origin")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err;

    int calls = 0;
    std::uint64_t lastRev = 0;
    ChangeOrigin lastOrigin = ChangeOrigin::Load;
    doc.setChangeListener([&](std::uint64_t rev, ChangeOrigin origin) {
        ++calls;
        lastRev = rev;
        lastOrigin = origin;
    });

    REQUIRE(doc.addBlock("Gain", "G", false, name, err));
    CHECK(calls == 1);
    CHECK(lastRev == doc.revision());
    CHECK(lastOrigin == ChangeOrigin::Script);

    // A GUI commit reports the Gui origin (so the host can skip echoing it back).
    NFlowModelDocument builder("m");
    REQUIRE(NFlowModelDocument::fromJsonString(doc.toJsonString(), "m", builder, err));
    REQUIRE(builder.addBlock("Sin", "S", false, name, err));
    REQUIRE(doc.replaceDiagram(builder.diagram(), ChangeOrigin::Gui, err));
    CHECK(calls == 2);
    CHECK(lastOrigin == ChangeOrigin::Gui);

    // Clearing the listener stops notifications.
    doc.setChangeListener(nullptr);
    REQUIRE(doc.setBlockParam("G", "Gain", "9", err));
    CHECK(calls == 2);
}
//=============================================================================
TEST_CASE("document typed parameters and geometry")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err;
    REQUIRE(doc.addBlock("Gain", "G", false, name, err));

    // A vector parameter round-trips as a JSON array.
    nlohmann::json vec = nlohmann::json::array({ 1.0, 2.0, 3.0 });
    REQUIRE(doc.setBlockParamJson("G", "Table", vec, err));
    nlohmann::json out;
    REQUIRE(doc.getBlockParamJson("G", "Table", out, err));
    CHECK(out.is_array());
    CHECK(out.size() == 3);
    CHECK(out[2].get<double>() == 3.0);

    // A matrix parameter (array of arrays) round-trips too.
    nlohmann::json mat = nlohmann::json::array(
        { nlohmann::json::array({ 1.0, 2.0 }), nlohmann::json::array({ 3.0, 4.0 }) });
    REQUIRE(doc.setBlockParamJson("G", "A", mat, err));
    REQUIRE(doc.getBlockParamJson("G", "A", out, err));
    CHECK(out.is_array());
    CHECK(out.size() == 2);
    CHECK(out[1][0].get<double>() == 3.0);

    // Read-only keys are rejected.
    CHECK_FALSE(doc.setBlockParamJson("G", "BlockType", vec, err));

    // Geometry: setBlockPosition stores [x,y] + size; getBlockPosition reports
    // [x y x2 y2].
    REQUIRE(doc.setBlockPosition("G", 10.0, 20.0, 60.0, 40.0, err));
    double x = 0, y = 0, x2 = 0, y2 = 0;
    REQUIRE(doc.getBlockPosition("G", x, y, x2, y2, err));
    CHECK(x == 10.0);
    CHECK(y == 20.0);
    CHECK(x2 == 70.0);
    CHECK(y2 == 60.0);
}
//=============================================================================
TEST_CASE("hierarchical editing by paths")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err;

    REQUIRE(doc.addBlock("SubSystem", "Sub", false, name, err));
    CHECK(name == "Sub");

    // A nested block is addressed by its "Sub/leaf" path.
    REQUIRE(doc.addBlock("Gain", "Sub/G", false, name, err));
    CHECK(name == "Sub/G");
    CHECK(doc.hasBlock("Sub/G"));
    CHECK_FALSE(doc.hasBlock("G")); // not at the root

    REQUIRE(doc.setBlockParam("Sub/G", "gain", "5", err));
    std::string v;
    REQUIRE(doc.getBlockParam("Sub/G", "gain", v, err));
    CHECK(v == "5");
    REQUIRE(doc.setBlockPosition("Sub/G", 1.0, 2.0, 10.0, 20.0, err));
    double x = 0, y = 0, x2 = 0, y2 = 0;
    REQUIRE(doc.getBlockPosition("Sub/G", x, y, x2, y2, err));
    CHECK(x == 1.0);
    CHECK(x2 == 11.0);

    // A line inside the subsystem is stored with leaf names in Sub's diagram.
    REQUIRE(doc.addBlock("Sin", "Sub/S", false, name, err));
    REQUIRE(doc.addLine("Sub/S", 1, "Sub/G", 1, true, err));

    // A cross-container line is rejected.
    REQUIRE(doc.addBlock("Gain", "Top", false, name, err));
    CHECK_FALSE(doc.addLine("Sub/S", 1, "Top", 1, true, err));

    // A nested delete removes only the nested block, not a root sibling.
    REQUIRE(doc.deleteBlock("Sub/G", err));
    CHECK_FALSE(doc.hasBlock("Sub/G"));
    CHECK(doc.hasBlock("Sub/S"));
    CHECK(doc.hasBlock("Top"));

    // The flat model round-trips (nested graph is under params.subsystem).
    NFlowModelDocument copy("m");
    REQUIRE(NFlowModelDocument::fromJsonString(doc.toJsonString(), "m", copy, err));
    CHECK(copy.hasBlock("Sub/S"));
}
//=============================================================================
TEST_CASE("port blocks are numbered and give the port count of their subsystem")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err, v;
    REQUIRE(doc.addBlock("SubSystem", "Sub", false, name, err));
    // An added Inport / Outport takes the next Port of its level.
    REQUIRE(doc.addBlock("Inport", "Sub/In1", false, name, err));
    REQUIRE(doc.addBlock("Inport", "Sub/In2", false, name, err));
    REQUIRE(doc.addBlock("Inport", "Sub/In3", false, name, err));
    REQUIRE(doc.addBlock("Outport", "Sub/Out1", false, name, err));
    REQUIRE(doc.getBlockParam("Sub/In3", "Port", v, err));
    CHECK(v == "3");
    REQUIRE(doc.getBlockParam("Sub/Out1", "Port", v, err));
    CHECK(v == "1");
    int nin = 0, nout = 0;
    REQUIRE(doc.blockPortCounts("Sub", nin, nout));
    CHECK(nin == 3);
    CHECK(nout == 1);

    // The third input of the subsystem accepts a line.
    REQUIRE(doc.addBlock("Constant", "C", false, name, err));
    REQUIRE(doc.addBlock("Gain", "G", false, name, err));
    CHECK(doc.addLine("C", 1, "Sub", 3, true, err));
    CHECK(doc.addLine("Sub", 1, "G", 1, true, err));
    CHECK_FALSE(doc.addLine("C", 1, "Sub", 4, true, err));

    // Deleting a port renumbers the others of its side.
    REQUIRE(doc.deleteBlock("Sub/In1", err));
    REQUIRE(doc.getBlockParam("Sub/In2", "Port", v, err));
    CHECK(v == "1");
    REQUIRE(doc.getBlockParam("Sub/In3", "Port", v, err));
    CHECK(v == "2");
    REQUIRE(doc.blockPortCounts("Sub", nin, nout));
    CHECK(nin == 2);
    CHECK_FALSE(doc.blockPortCounts("Missing", nin, nout));
}
//=============================================================================
TEST_CASE("document layoutSystem arranges blocks into layers")
{
    loadCatalog();
    NFlowModelDocument doc("m");
    std::string name, err;
    REQUIRE(doc.addBlock("Sin", "S", false, name, err));
    REQUIRE(doc.addBlock("Gain", "G", false, name, err));
    REQUIRE(doc.addBlock("Scope", "Sc", false, name, err));
    REQUIRE(doc.addLine("S", 1, "G", 1, true, err));
    REQUIRE(doc.addLine("G", 1, "Sc", 1, true, err));

    REQUIRE(doc.layoutSystem("", err));
    double xs = 0, ys = 0, xs2 = 0, ys2 = 0;
    double xg = 0, yg = 0, xg2 = 0, yg2 = 0;
    double xc = 0, yc = 0, xc2 = 0, yc2 = 0;
    REQUIRE(doc.getBlockPosition("S", xs, ys, xs2, ys2, err));
    REQUIRE(doc.getBlockPosition("G", xg, yg, xg2, yg2, err));
    REQUIRE(doc.getBlockPosition("Sc", xc, yc, xc2, yc2, err));
    // Strictly increasing columns along the chain.
    CHECK(xs < xg);
    CHECK(xg < xc);

    CHECK_FALSE(doc.layoutSystem("Nope", err));
}
//=============================================================================
TEST_CASE("registry: auto names, handles, dirty and close")
{
    auto& reg = NFlowModelRegistry::instance();
    reg.clear();
    double h1 = 0, h2 = 0;
    std::string n1, n2, err;
    REQUIRE(reg.createEmpty("", h1, n1, err));
    CHECK(n1 == "untitled");
    REQUIRE(reg.createEmpty("", h2, n2, err));
    CHECK(n2 == "untitled1");
    CHECK(h1 != h2);

    CHECK(reg.resolveByHandle(h1) != nullptr);
    CHECK(reg.resolveByName("untitled") != nullptr);
    CHECK(reg.isLoaded("untitled"));

    // Collision on explicit name.
    double h3 = 0;
    std::string n3;
    CHECK_FALSE(reg.createEmpty("untitled", h3, n3, err));

    REQUIRE(reg.close("untitled"));
    CHECK(reg.resolveByHandle(h1) == nullptr);
    CHECK_FALSE(reg.isLoaded("untitled"));
}
//=============================================================================
TEST_CASE("registry: current context tracks system and block")
{
    auto& reg = NFlowModelRegistry::instance();
    reg.clear();
    CHECK(reg.currentSystem().empty());
    CHECK(reg.currentBlock().empty());

    double h = 0;
    std::string n, err;
    REQUIRE(reg.createEmpty("ctx", h, n, err));
    reg.setCurrentSystem("ctx");
    reg.setCurrentBlock("ctx/Gain");
    CHECK(reg.currentSystem() == "ctx");
    CHECK(reg.currentBlock() == "ctx/Gain");

    // Closing the current model clears the context.
    REQUIRE(reg.close("ctx"));
    CHECK(reg.currentSystem().empty());
    CHECK(reg.currentBlock().empty());
}
//=============================================================================
TEST_CASE("registry: block handles allocate, resolve and invalidate (gcbh)")
{
    auto& reg = NFlowModelRegistry::instance();
    reg.clear();

    double mh = 0;
    std::string n, err;
    REQUIRE(reg.createEmpty("m", mh, n, err));

    // A block handle is allocated on demand and is idempotent per block path.
    double h1 = reg.handleForBlock("m/Gain");
    CHECK(reg.handleForBlock("m/Gain") == h1);

    // It draws from the same sequence as model handles, so it never collides.
    CHECK(h1 != mh);

    std::string path;
    CHECK(reg.resolveBlockHandle(h1, path));
    CHECK(path == "m/Gain");

    double h2 = reg.handleForBlock("m/Sum");
    CHECK(h2 != h1);

    // This is the path gcbh uses: current block -> its handle.
    reg.setCurrentBlock("m/Gain");
    CHECK(reg.handleForBlock(reg.currentBlock()) == h1);

    // Explicit invalidation (delete_block) drops just that handle.
    reg.invalidateBlockHandle("m/Gain");
    CHECK_FALSE(reg.resolveBlockHandle(h1, path));
    CHECK(reg.resolveBlockHandle(h2, path));

    // Closing the model invalidates the remaining block handles under it.
    REQUIRE(reg.close("m"));
    CHECK_FALSE(reg.resolveBlockHandle(h2, path));
}
//=============================================================================
TEST_CASE("document keeps the key order of the loaded text")
{
    loadCatalog();
    const std::string text = R"({"format":"nflow-3","version":"1.0.0","name":"m",)"
                             R"("runtime":2,"blocks":[{"type":"Gain","id":"G","y":5,"x":4,)"
                             R"("params":{"Gain":2,"Alpha":1}}],"connections":[],"zeta":1})";
    NFlowModelDocument doc("m");
    std::string err;
    REQUIRE(NFlowModelDocument::fromJsonString(text, "m", doc, err));
    const std::string out = doc.toJsonString();
    // Root and block keys keep the text order, nested params too.
    CHECK(out.find("\"format\"") < out.find("\"version\""));
    CHECK(out.find("\"runtime\"") < out.find("\"blocks\""));
    CHECK(out.find("\"type\"") < out.find("\"id\""));
    CHECK(out.find("\"y\"") < out.find("\"x\""));
    CHECK(out.find("\"Gain\"") < out.find("\"Alpha\""));
    // A key the text does not have takes its canonical place, after the known ones.
    std::string name;
    REQUIRE(doc.addBlock("Sin", "S", false, name, err));
    const std::string out2 = doc.toJsonString();
    const size_t sine = out2.find("\"S\"");
    REQUIRE(sine != std::string::npos);
    CHECK(out2.find("\"type\"", sine) < out2.find("\"x\"", sine));
    // Saving twice gives the same text.
    CHECK(doc.toJsonString() == out2);
    // A GUI commit carries its own order.
    REQUIRE(doc.replaceDiagramText(
        R"({"version":"1.0.0","format":"nflow-3","blocks":[],"connections":[],"runtime":3})",
        ChangeOrigin::Gui, err));
    const std::string out3 = doc.toJsonString();
    CHECK(out3.find("\"version\"") < out3.find("\"format\""));
    CHECK(out3.find("\"connections\"") < out3.find("\"runtime\""));
}
//=============================================================================
