//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <algorithm>
#include <cmath>
#include <string>
#include <vector>
#include <nlohmann/json.hpp>
#include "FieldNames.hpp"
//=============================================================================
namespace nflow {
//=============================================================================
// The ports of one diagram level (a model, the inside of a subsystem) are its
// Inport blocks (inputs) and Outport blocks (outputs). Their Port parameter
// (1..N) sets the order; a port block without a Port follows, in document
// order. A port is named by params.name, else by the block id.
struct PortBlockRef
{
    std::string id;
    std::string name;
};
//=============================================================================
inline std::string
portBlockId(const nlohmann::json& b)
{
    if (!b.is_object() || !b.contains(kId)) {
        return std::string();
    }
    return b[kId].is_string() ? b[kId].get<std::string>() : b[kId].dump();
}
//=============================================================================
inline std::vector<PortBlockRef>
portBlocks(const nlohmann::json& diagram, bool inputs)
{
    const std::string type = inputs ? kInport : kOutport;
    struct Entry
    {
        double order;
        PortBlockRef ref;
    };
    std::vector<Entry> entries;
    if (!diagram.is_object() || !diagram.contains(kBlocks) || !diagram[kBlocks].is_array()) {
        return {};
    }
    size_t index = 0;
    for (const nlohmann::json& b : diagram[kBlocks]) {
        ++index;
        if (!b.is_object() || !b.contains(kType) || !b[kType].is_string()
            || b[kType].get<std::string>() != type) {
            continue;
        }
        const nlohmann::json* params
            = (b.contains(kParams) && b[kParams].is_object()) ? &b[kParams] : nullptr;
        double order = 1e9 + static_cast<double>(index);
        if (params && params->contains(kPort) && (*params)[kPort].is_number()) {
            order = (*params)[kPort].get<double>();
        }
        PortBlockRef ref;
        ref.id = portBlockId(b);
        if (params && params->contains(kName) && (*params)[kName].is_string()) {
            ref.name = (*params)[kName].get<std::string>();
        }
        if (ref.name.empty()) {
            ref.name = ref.id;
        }
        entries.push_back({ order, std::move(ref) });
    }
    std::stable_sort(entries.begin(), entries.end(),
        [](const Entry& a, const Entry& b) { return a.order < b.order; });
    std::vector<PortBlockRef> out;
    out.reserve(entries.size());
    for (auto& e : entries) {
        out.push_back(std::move(e.ref));
    }
    return out;
}
//=============================================================================
// The ports as a JSON list [{ "id", "name" }], in port order.
inline nlohmann::json
portBlockList(const nlohmann::json& diagram, bool inputs)
{
    nlohmann::json list = nlohmann::json::array();
    for (const PortBlockRef& p : portBlocks(diagram, inputs)) {
        list.push_back(nlohmann::json { { kId, p.id }, { kName, p.name } });
    }
    return list;
}
//=============================================================================
// Puts the Inport / Outport blocks of a block list in Port order, within the
// slots they hold (the other blocks, such as Goto / From, keep their place).
inline void
orderPortSlots(std::vector<nlohmann::json>& blocks)
{
    std::vector<size_t> slots;
    std::vector<std::pair<double, nlohmann::json>> ports;
    for (size_t i = 0; i < blocks.size(); ++i) {
        const nlohmann::json& b = blocks[i];
        if (!b.is_object() || !b.contains(kType) || !b[kType].is_string()
            || !isPortBlockType(b[kType].get<std::string>())) {
            continue;
        }
        double order = 1e9 + static_cast<double>(i);
        if (b.contains(kParams) && b[kParams].is_object() && b[kParams].contains(kPort)
            && b[kParams][kPort].is_number()) {
            order = b[kParams][kPort].get<double>();
        }
        slots.push_back(i);
        ports.emplace_back(order, b);
    }
    std::stable_sort(
        ports.begin(), ports.end(), [](const auto& a, const auto& b) { return a.first < b.first; });
    for (size_t k = 0; k < slots.size(); ++k) {
        blocks[slots[k]] = std::move(ports[k].second);
    }
}
//=============================================================================
// The Port numbers of the Inport (or Outport) blocks of one level are integers
// from 1, each used once: "" when they are, else the diagnostic. `where`
// completes the message (" of the subsystem 'a/b'", or "").
inline std::string
checkPortNumbers(const nlohmann::json& diagram, bool inputs, const std::string& where)
{
    const std::string type = inputs ? kInport : kOutport;
    if (!diagram.is_object() || !diagram.contains(kBlocks) || !diagram[kBlocks].is_array()) {
        return std::string();
    }
    std::vector<std::pair<long long, std::string>> seen;
    for (const nlohmann::json& b : diagram[kBlocks]) {
        if (!b.is_object() || !b.contains(kType) || !b[kType].is_string()
            || b[kType].get<std::string>() != type || !b.contains(kParams)
            || !b[kParams].is_object() || !b[kParams].contains(kPort)
            || !b[kParams][kPort].is_number()) {
            continue;
        }
        const std::string id = portBlockId(b);
        const double port = b[kParams][kPort].get<double>();
        if (!(port >= 1.0) || port != std::floor(port)) {
            return "invalidPortNumber: the port block '" + id + "'" + where + " has Port "
                + b[kParams][kPort].dump() + "; a Port is an integer from 1";
        }
        const long long n = static_cast<long long>(port);
        for (const auto& [k, other] : seen) {
            if (k == n) {
                return "duplicatePortNumber: the port blocks '" + other + "' and '" + id + "'"
                    + where + " both have Port " + std::to_string(n);
            }
        }
        seen.emplace_back(n, id);
    }
    return std::string();
}
//=============================================================================
} // namespace nflow
//=============================================================================
