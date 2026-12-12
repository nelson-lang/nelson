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
#include <map>
#include "GraphicsLinks.hpp"
#include "graphics_object_getBuiltin.hpp"
#include "graphics_object_setBuiltin.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GraphicsObject.hpp"
#include "NelsonConfiguration.hpp"
#include "Evaluator.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
struct GraphicsLink
{
    std::vector<int64> targets;
    std::vector<std::wstring> names;
    bool enabled = true;
    bool axesLink = false;
};
//=============================================================================
static std::map<int64, GraphicsLink> links;
static int64 nextLinkId = 1;
// a set made by a link does not start another propagation
static bool propagating = false;
//=============================================================================
static bool
isLiveHandle(int64 handle);
//=============================================================================
static void
copyLinkedValues(const GraphicsLink& link, int64 source, const std::vector<std::wstring>& names);
//=============================================================================
static bool
contains(const std::vector<int64>& handles, int64 handle);
//=============================================================================
static void
setLinkedValues(int64 target, const ArrayOfVector& values);
//=============================================================================
int64
createGraphicsLink(
    const std::vector<int64>& targets, const std::vector<std::wstring>& names, bool axesLink)
{
    GraphicsLink link;
    link.targets = targets;
    link.names = names;
    link.axesLink = axesLink;
    setLinkedPropertiesNotifier(&propagateGraphicsLinks);
    setLinkedLimitsQuery(&linkedAxesLimits);
    const int64 id = nextLinkId++;
    links[id] = link;
    return id;
}
//=============================================================================
void
deleteGraphicsLink(int64 id)
{
    links.erase(id);
}
//=============================================================================
bool
setGraphicsLinkEnabled(int64 id, bool enabled)
{
    auto it = links.find(id);
    if (it == links.end()) {
        return false;
    }
    it->second.enabled = enabled;
    return true;
}
//=============================================================================
bool
setGraphicsLinkTargets(int64 id, const std::vector<int64>& targets)
{
    auto it = links.find(id);
    if (it == links.end()) {
        return false;
    }
    it->second.targets = targets;
    return true;
}
//=============================================================================
bool
setGraphicsLinkProperties(int64 id, const std::vector<std::wstring>& names)
{
    auto it = links.find(id);
    if (it == links.end()) {
        return false;
    }
    it->second.names = names;
    return true;
}
//=============================================================================
std::vector<int64>
graphicsLinkTargets(int64 id)
{
    std::vector<int64> live;
    auto it = links.find(id);
    if (it == links.end()) {
        return live;
    }
    live.reserve(it->second.targets.size());
    for (int64 handle : it->second.targets) {
        if (isLiveHandle(handle)) {
            live.push_back(handle);
        }
    }
    it->second.targets = live;
    return live;
}
//=============================================================================
void
unlinkAxes(const std::vector<int64>& targets)
{
    for (auto it = links.begin(); it != links.end();) {
        GraphicsLink& link = it->second;
        if (link.axesLink) {
            link.targets.erase(std::remove_if(link.targets.begin(), link.targets.end(),
                                   [&](int64 handle) { return contains(targets, handle); }),
                link.targets.end());
            if (link.targets.size() < 2) {
                it = links.erase(it);
                continue;
            }
        }
        ++it;
    }
}
//=============================================================================
void
syncGraphicsLink(int64 id)
{
    const std::vector<int64> live = graphicsLinkTargets(id);
    auto it = links.find(id);
    if (live.size() < 2 || it == links.end() || !it->second.enabled) {
        return;
    }
    copyLinkedValues(it->second, live[0], it->second.names);
}
//=============================================================================
void
propagateGraphicsLinks(int64 handle, const std::vector<std::wstring>& names)
{
    if (links.empty() || propagating || names.empty()) {
        return;
    }
    // a copy: a callback run by a set may create or delete links
    const std::map<int64, GraphicsLink> current = links;
    for (const auto& entry : current) {
        const GraphicsLink& link = entry.second;
        if (!link.enabled || !contains(link.targets, handle)) {
            continue;
        }
        std::vector<std::wstring> linked;
        for (const std::wstring& name : names) {
            if (std::find(link.names.begin(), link.names.end(), name) != link.names.end()) {
                linked.push_back(name);
            }
        }
        if (!linked.empty()) {
            copyLinkedValues(link, handle, linked);
        }
    }
}
//=============================================================================
std::vector<std::pair<int64, std::wstring>>
linkedAxesLimits(int64 handle)
{
    std::vector<std::pair<int64, std::wstring>> result;
    for (const auto& entry : links) {
        const GraphicsLink& link = entry.second;
        if (!link.enabled || !contains(link.targets, handle)) {
            continue;
        }
        std::wstring dimensions;
        for (const auto& [name, letter] : { std::pair<const wchar_t*, wchar_t> { L"XLim", L'x' },
                 { L"YLim", L'y' }, { L"ZLim", L'z' } }) {
            if (std::find(link.names.begin(), link.names.end(), name) != link.names.end()) {
                dimensions.push_back(letter);
            }
        }
        if (dimensions.empty()) {
            continue;
        }
        for (int64 target : link.targets) {
            if (target == handle || !isLiveHandle(target)) {
                continue;
            }
            auto found = std::find_if(result.begin(), result.end(),
                [target](const auto& item) { return item.first == target; });
            if (found == result.end()) {
                result.emplace_back(target, dimensions);
            } else {
                for (wchar_t letter : dimensions) {
                    if (found->second.find(letter) == std::wstring::npos) {
                        found->second.push_back(letter);
                    }
                }
            }
        }
    }
    return result;
}
//=============================================================================
static void
copyLinkedValues(const GraphicsLink& link, int64 source, const std::vector<std::wstring>& names)
{
    Evaluator* eval
        = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    const ArrayOf sourceHandle = graphicsObjectHandle(source, false);
    // the view is set on its own, after the camera: a camera from axes of other limits
    // would turn it, and a view equal to the stored one would not be applied again
    ArrayOfVector values;
    ArrayOfVector viewValue;
    for (const std::wstring& name : names) {
        ArrayOfVector query;
        query << sourceHandle;
        query << ArrayOf::characterArray(name);
        try {
            ArrayOfVector result = graphics_object_getBuiltin(eval, 1, query);
            if (result.empty()) {
                continue;
            }
            ArrayOfVector& destination = name == GO_VIEW_PROPERTY_NAME_STR ? viewValue : values;
            destination << ArrayOf::characterArray(name);
            destination << result[0];
        } catch (...) {
            // a property the source does not have is not linked from it
        }
    }
    propagating = true;
    for (int64 target : link.targets) {
        if (target == source || !isLiveHandle(target)) {
            continue;
        }
        setLinkedValues(target, values);
        setLinkedValues(target, viewValue);
    }
    propagating = false;
}
//=============================================================================
static void
setLinkedValues(int64 target, const ArrayOfVector& values)
{
    if (values.empty()) {
        return;
    }
    ArrayOfVector arguments;
    arguments << graphicsObjectHandle(target, false);
    for (const ArrayOf& value : values) {
        arguments << value;
    }
    try {
        graphics_object_setBuiltin(0, arguments);
    } catch (...) {
        // a target that refuses a value keeps its own
    }
}
//=============================================================================
static bool
isLiveHandle(int64 handle)
{
    return graphicsObjectFromHandle(handle, false) != nullptr;
}
//=============================================================================
static bool
contains(const std::vector<int64>& handles, int64 handle)
{
    return std::find(handles.begin(), handles.end(), handle) != handles.end();
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
