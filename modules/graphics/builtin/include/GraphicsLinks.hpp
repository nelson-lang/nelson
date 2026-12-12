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
#include <string>
#include <utility>
#include <vector>
#include "Types.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// Links that keep properties equal across graphics objects (linkprop, linkaxes): a linked
// property set on one target is set on the other targets too.
int64
createGraphicsLink(
    const std::vector<int64>& targets, const std::vector<std::wstring>& names, bool axesLink);
//=============================================================================
void
deleteGraphicsLink(int64 id);
//=============================================================================
bool
setGraphicsLinkEnabled(int64 id, bool enabled);
//=============================================================================
bool
setGraphicsLinkTargets(int64 id, const std::vector<int64>& targets);
//=============================================================================
bool
setGraphicsLinkProperties(int64 id, const std::vector<std::wstring>& names);
//=============================================================================
// The targets of a link still alive, an empty list for an unknown link.
std::vector<int64>
graphicsLinkTargets(int64 id);
//=============================================================================
// Takes axes out of the links made by linkaxes.
void
unlinkAxes(const std::vector<int64>& targets);
//=============================================================================
// Sets the linked properties of every target to the values of the first live one.
void
syncGraphicsLink(int64 id);
//=============================================================================
// After a set on an object: its linked properties among those set go to the other targets.
void
propagateGraphicsLinks(int64 handle, const std::vector<std::wstring>& names);
//=============================================================================
std::vector<std::pair<int64, std::wstring>>
linkedAxesLimits(int64 handle);
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
