//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NFlowBlockCatalog.hpp"
#include "FieldNames.hpp"
#include "NFlowPortBlocks.hpp"
#include <algorithm>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
//=============================================================================
namespace fs = std::filesystem;
using json = nlohmann::json;
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
NFlowBlockCatalog&
NFlowBlockCatalog::instance()
{
    static NFlowBlockCatalog s_instance;
    return s_instance;
}
//=============================================================================
void
NFlowBlockCatalog::registerManifest(const json& manifest)
{
    if (!manifest.contains(nflow::kBlocks) || !manifest[nflow::kBlocks].is_array()) {
        return;
    }
    std::string libId = manifest.value(nflow::kId, std::string());
    for (const auto& b : manifest[nflow::kBlocks]) {
        if (!b.contains(nflow::kType) || !b[nflow::kType].is_string()) {
            continue;
        }
        BlockCatalogEntry entry;
        entry.type = b[nflow::kType].get<std::string>();
        entry.libraryId = libId;
        if (b.contains("defaultParams") && b["defaultParams"].is_object()) {
            entry.defaultParams = b["defaultParams"];
        } else {
            entry.defaultParams = json::object();
        }
        if (b.contains("paramSpecs") && b["paramSpecs"].is_object()) {
            entry.paramSpecs = b["paramSpecs"];
        } else {
            entry.paramSpecs = json::object();
        }
        if (b.contains(nflow::kInputs) && b[nflow::kInputs].is_array()) {
            entry.inputCount = static_cast<int>(b[nflow::kInputs].size());
        }
        if (b.contains(nflow::kOutputs) && b[nflow::kOutputs].is_array()) {
            entry.outputCount = static_cast<int>(b[nflow::kOutputs].size());
        }
        entry.width = b.value(nflow::kWidth, 80);
        entry.height = b.value(nflow::kHeight, 80);
        std::lock_guard<std::mutex> lock(m_mutex);
        m_entries[entry.type] = std::move(entry);
    }
}
//=============================================================================
void
NFlowBlockCatalog::ensureLoaded()
{
    // The builtin layer does the one-time load from the module libraries path.
    // This hook stays a no-op so the core does not depend on the module-path code.
}
//=============================================================================
void
NFlowBlockCatalog::loadManifestDirectory(const std::wstring& directory)
{
    fs::path dir(directory);
    std::error_code ec;
    if (!fs::exists(dir, ec) || !fs::is_directory(dir, ec)) {
        return;
    }
    for (const auto& sub : fs::directory_iterator(dir, ec)) {
        if (!sub.is_directory()) {
            continue;
        }
        fs::path manifestPath = sub.path() / "library.json";
        if (!fs::exists(manifestPath, ec)) {
            continue;
        }
        std::ifstream ifs(manifestPath);
        if (!ifs.is_open()) {
            continue;
        }
        try {
            json manifest = json::parse(ifs);
            registerManifest(manifest);
        } catch (const json::exception&) {
        }
    }
}
//=============================================================================
bool
NFlowBlockCatalog::resolveType(
    const std::string& source, std::string& outType, bool& ambiguous) const
{
    ambiguous = false;
    std::lock_guard<std::mutex> lock(m_mutex);

    // Dotted editor alias: nflow.<libraryId>.<type>  e.g. nflow.builtin.math.Gain
    if (source.rfind("nflow.", 0) == 0) {
        auto pos = source.rfind('.');
        if (pos != std::string::npos && pos + 1 < source.size()) {
            std::string t = source.substr(pos + 1);
            if (m_entries.count(t)) {
                outType = t;
                return true;
            }
        }
    }
    if (source.rfind("nflow/", 0) == 0) {
        auto pos = source.rfind('/');
        if (pos != std::string::npos && pos + 1 < source.size()) {
            std::string t = source.substr(pos + 1);
            auto it = m_entries.find(t);
            if (it != m_entries.end()) {
                outType = t;
                return true;
            }
        }
        return false;
    }
    auto it = m_entries.find(source);
    if (it != m_entries.end()) {
        outType = source;
        return true;
    }
    return false;
}
//=============================================================================
bool
NFlowBlockCatalog::hasType(const std::string& type) const
{
    std::lock_guard<std::mutex> lock(m_mutex);
    return m_entries.count(type) != 0;
}
//=============================================================================
const BlockCatalogEntry*
NFlowBlockCatalog::find(const std::string& type) const
{
    std::lock_guard<std::mutex> lock(m_mutex);
    auto it = m_entries.find(type);
    return (it == m_entries.end()) ? nullptr : &it->second;
}
//=============================================================================
std::vector<std::string>
NFlowBlockCatalog::types() const
{
    std::lock_guard<std::mutex> lock(m_mutex);
    std::vector<std::string> out;
    out.reserve(m_entries.size());
    for (const auto& kv : m_entries) {
        out.push_back(kv.first);
    }
    return out;
}
//=============================================================================
void
NFlowBlockCatalog::clear()
{
    std::lock_guard<std::mutex> lock(m_mutex);
    m_entries.clear();
    m_builtinLoaded = false;
}
//=============================================================================
namespace {
    // A count parameter (a number or a numeric text), at least `min`.
    int
    countParam(const nlohmann::json& params, const char* key, int fallback, int min = 1)
    {
        double v = fallback;
        if (params.contains(key)) {
            const nlohmann::json& p = params[key];
            if (p.is_number()) {
                v = p.get<double>();
            } else if (p.is_string()) {
                try {
                    size_t used = 0;
                    const std::string s = p.get<std::string>();
                    v = std::stod(s, &used);
                    if (s.find_first_not_of(" \t", used) != std::string::npos) {
                        v = fallback;
                    }
                } catch (const std::exception&) {
                    v = fallback;
                }
            }
        }
        const int n = static_cast<int>(v);
        return n < min ? min : n;
    }
    //=========================================================================
    std::string
    textParam(const nlohmann::json& params, const char* key, const std::string& fallback)
    {
        return (params.contains(key) && params[key].is_string()) ? params[key].get<std::string>()
                                                                 : fallback;
    }
    //=========================================================================
    // The operators of a Sum / Product Inputs ("+-", "*/", "|" spacers), or a
    // count; 0 when the text is neither.
    int
    operatorCount(const nlohmann::json& params, const char* ops)
    {
        if (!params.contains("Inputs")) {
            return 0;
        }
        const nlohmann::json& p = params["Inputs"];
        if (p.is_number()) {
            return static_cast<int>(p.get<double>());
        }
        if (!p.is_string()) {
            return 0;
        }
        const std::string s = p.get<std::string>();
        if (!s.empty() && s.find_first_not_of("0123456789 ") == std::string::npos) {
            return std::atoi(s.c_str());
        }
        int n = 0;
        for (char c : s) {
            if (std::strchr(ops, c) != nullptr) {
                ++n;
            }
        }
        return n;
    }
    //=========================================================================
    // A checkbox parameter: true, 1 or the text 'on'.
    bool
    onParam(const nlohmann::json& params, const char* key)
    {
        if (!params.contains(key)) {
            return false;
        }
        const nlohmann::json& p = params[key];
        if (p.is_boolean()) {
            return p.get<bool>();
        }
        if (p.is_number()) {
            return p.get<double>() != 0.0;
        }
        return p.is_string() && (p.get<std::string>() == "on" || p.get<std::string>() == "true");
    }
    //=========================================================================
    // Extra inputs of a conditional subsystem (its control ports).
    int
    controlInputs(const nlohmann::json& params)
    {
        const nlohmann::json* cp = nullptr;
        if (params.contains("controlPort") && params["controlPort"].is_object()) {
            cp = &params["controlPort"];
        } else if (params.contains(nflow::kSubsystem) && params[nflow::kSubsystem].is_object()
            && params[nflow::kSubsystem].contains("controlPort")
            && params[nflow::kSubsystem]["controlPort"].is_object()) {
            cp = &params[nflow::kSubsystem]["controlPort"];
        }
        if (cp == nullptr) {
            return 0;
        }
        const std::string kind = textParam(*cp, "kind", "");
        if (kind == "enableTrigger") {
            return 2;
        }
        if (kind == "forIterator") {
            return textParam(*cp, "IterationSource", "internal") == "external" ? 1 : 0;
        }
        if (kind == "enable" || kind == "trigger" || kind == "reset" || kind == "action"
            || kind == "functionCall") {
            return 1;
        }
        return 0;
    }
} // namespace
//=============================================================================
void
instancePortCount(const nlohmann::json& block, int& inputs, int& outputs)
{
    const std::string type = (block.contains(nflow::kType) && block[nflow::kType].is_string())
        ? block[nflow::kType].get<std::string>()
        : std::string();
    const BlockCatalogEntry* entry = NFlowBlockCatalog::instance().find(type);
    inputs = entry ? entry->inputCount : 0;
    outputs = entry ? entry->outputCount : 0;
    const nlohmann::json params
        = (block.contains(nflow::kParams) && block[nflow::kParams].is_object())
        ? block[nflow::kParams]
        : nlohmann::json::object();
    if (type == nflow::kSubSystemType) {
        if (!params.contains(nflow::kSubsystem) || !params[nflow::kSubsystem].is_object()) {
            return;
        }
        inputs = static_cast<int>(nflow::portBlocks(params[nflow::kSubsystem], true).size())
            + controlInputs(params);
        outputs = static_cast<int>(nflow::portBlocks(params[nflow::kSubsystem], false).size());
    } else if (type == "Sum") {
        inputs = std::max(1, operatorCount(params, "+-"));
    } else if (type == "Product") {
        const int n = operatorCount(params, "*/");
        inputs = n >= 1 ? n : 3;
    } else if (type == "Logic") {
        inputs
            = textParam(params, "Operator", "AND") == "NOT" ? 1 : countParam(params, "Inputs", 2);
    } else if (type == "MinMax") {
        inputs = countParam(params, "Inputs", 1);
    } else if (type == "Mux") {
        inputs = countParam(params, "Inputs", 1);
    } else if (type == "Demux") {
        outputs = countParam(params, "Outputs", 1);
    } else if (type == "stringConcatenate") {
        inputs = countParam(params, "Inputs", 2);
    } else if (type == "Lookup_n-D") {
        inputs = countParam(params, "NumberOfTableDimensions", 2);
    } else if (type == "MultiPortSwitch") {
        inputs = countParam(params, "DataPortCount", 1) + 1;
    } else if (type == "Trigonometry") {
        const std::string fn = textParam(params, "Function", "sin");
        inputs = fn == "atan2" ? 2 : 1;
        outputs = fn == "sincos" ? 2 : 1;
    } else if (type == "Math") {
        const std::string fn = textParam(params, "Function", "exp");
        inputs = (fn == "pow" || fn == "hypot" || fn == "rem" || fn == "mod") ? 2 : 1;
    } else if (type == "BusCreator") {
        const int names = params.contains("MemberNames") && params["MemberNames"].is_array()
            ? static_cast<int>(params["MemberNames"].size())
            : 0;
        inputs = std::max(2, countParam(params, "Inputs", names, 0));
    } else if (type == "DiscreteIntegrator") {
        // u, then the reset port, then the initial condition port; y, then the
        // saturation port, then the state port.
        inputs = 1 + (textParam(params, "ExternalReset", "none") != "none" ? 1 : 0)
            + (textParam(params, "InitialConditionSource", "internal") == "external" ? 1 : 0);
        outputs = 1 + (onParam(params, "ShowSaturationPort") ? 1 : 0)
            + (onParam(params, "ShowStatePort") ? 1 : 0);
    } else if (type == "Delay") {
        // u, d (delay length), enable, external reset, x0 (initial condition).
        inputs = 1 + (textParam(params, "DelayLengthSource", "Dialog") == "Input port" ? 1 : 0)
            + (onParam(params, "ShowEnablePort") ? 1 : 0)
            + (textParam(params, "ExternalReset", "None") != "None" ? 1 : 0)
            + (textParam(params, "InitialConditionSource", "Dialog") == "Input port" ? 1 : 0);
    } else if (type == "BusSelector") {
        const bool asBus = params.contains("OutputAsBus") && params["OutputAsBus"].is_boolean()
            && params["OutputAsBus"].get<bool>();
        const int paths = params.contains("SelectedSignals") && params["SelectedSignals"].is_array()
            ? static_cast<int>(params["SelectedSignals"].size())
            : 0;
        outputs = asBus ? 1 : std::max(1, paths);
    }
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
