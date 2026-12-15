//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <fstream>
#include <functional>
#include <map>
#include <queue>
#include <string>
#include <vector>
#include <nlohmann/json.hpp>
#include "ReadUserModules.hpp"
#include "GetExternalModulesPath.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::vector<std::string>
readModuleDependencies(const std::wstring& modulePath)
{
    std::vector<std::string> names;
    std::wstring moduleJsonPath = modulePath + std::wstring(L"/module.json");
#ifdef _MSC_VER
    std::ifstream jsonFile(moduleJsonPath);
#else
    std::ifstream jsonFile(wstring_to_utf8(moduleJsonPath));
#endif
    if (!jsonFile.is_open()) {
        return names;
    }
    try {
        nlohmann::json data = nlohmann::json::parse(jsonFile);
        if (data.is_object() && data.contains("dependencies") && data["dependencies"].is_object()) {
            for (auto it = data["dependencies"].begin(); it != data["dependencies"].end(); ++it) {
                names.push_back(it.key());
            }
        }
    } catch (const nlohmann::json::exception&) {
        names.clear();
    }
    return names;
}
//=============================================================================
// Kahn's algorithm: a module comes after the installed modules it depends on.
// Among modules that are ready, the order of modules.json is kept. Modules of a
// dependency cycle keep that order too, after the others.
static void
sortByDependencies(std::vector<std::tuple<std::wstring, std::wstring, bool>>& userModules)
{
    const size_t n = userModules.size();
    if (n < 2) {
        return;
    }
    std::map<std::string, size_t> indexOf;
    for (size_t k = 0; k < n; ++k) {
        indexOf[wstring_to_utf8(std::get<0>(userModules[k]))] = k;
    }
    std::vector<std::vector<size_t>> dependents(n);
    std::vector<size_t> pending(n, 0);
    for (size_t k = 0; k < n; ++k) {
        std::vector<std::string> dependencies = readModuleDependencies(std::get<1>(userModules[k]));
        std::sort(dependencies.begin(), dependencies.end());
        dependencies.erase(
            std::unique(dependencies.begin(), dependencies.end()), dependencies.end());
        for (const std::string& name : dependencies) {
            auto found = indexOf.find(name);
            if (found != indexOf.end() && found->second != k) {
                dependents[found->second].push_back(k);
                ++pending[k];
            }
        }
    }
    std::priority_queue<size_t, std::vector<size_t>, std::greater<size_t>> ready;
    for (size_t k = 0; k < n; ++k) {
        if (pending[k] == 0) {
            ready.push(k);
        }
    }
    std::vector<size_t> order;
    order.reserve(n);
    std::vector<bool> placed(n, false);
    while (!ready.empty()) {
        size_t k = ready.top();
        ready.pop();
        order.push_back(k);
        placed[k] = true;
        for (size_t next : dependents[k]) {
            if (--pending[next] == 0) {
                ready.push(next);
            }
        }
    }
    for (size_t k = 0; k < n; ++k) {
        if (!placed[k]) {
            order.push_back(k);
        }
    }
    std::vector<std::tuple<std::wstring, std::wstring, bool>> sorted;
    sorted.reserve(n);
    for (size_t k : order) {
        sorted.push_back(userModules[k]);
    }
    userModules.swap(sorted);
}
//=============================================================================
bool
ReadUserModules(
    std::vector<std::tuple<std::wstring, std::wstring, bool>>& userModules, bool reverse)
{
    std::wstring modulesJsonPath = GetExternalModulesPath() + std::wstring(L"modules.json");
#ifdef _MSC_VER
    std::ifstream jsonFile(modulesJsonPath);
#else
    std::ifstream jsonFile(wstring_to_utf8(modulesJsonPath));
#endif
    if (!jsonFile.is_open()) {
        return true;
    }
    nlohmann::json data;
    try {
        data = nlohmann::json::parse(jsonFile);
    } catch (const nlohmann::json::exception&) {
        return false;
    }
    jsonFile.close();
    if (data.is_array() && data.empty()) {
        return true;
    }
    if (!data.is_object()) {
        return false;
    }
    for (auto it = data.begin(); it != data.end(); ++it) {
        const auto& moduleData = it.value();
        if (!moduleData.is_object() || !moduleData.contains("path")
            || !moduleData["path"].is_string() || !moduleData.contains("load")
            || !moduleData["load"].is_boolean() || !moduleData.contains("version")
            || !moduleData["version"].is_string()) {
            return false;
        }
        std::tuple<std::wstring, std::wstring, bool> module = std::make_tuple(
            utf8_to_wstring(it.key()), utf8_to_wstring(moduleData["path"].get<std::string>()),
            moduleData["load"].get<bool>());
        userModules.push_back(module);
    }
    sortByDependencies(userModules);
    if (reverse) {
        if (!userModules.empty()) {
            std::reverse(userModules.begin(), userModules.end());
        }
    }
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
