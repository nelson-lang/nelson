//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "graphics_linkBuiltin.hpp"
#include "GraphicsLinks.hpp"
#include "GOHelpers.hpp"
#include "Error.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static std::vector<int64>
handlesOf(const ArrayOf& value);
//=============================================================================
static std::vector<std::wstring>
namesOf(const ArrayOf& value);
//=============================================================================
// id = nelson.graphics.internal.graphicsLink('create', targets, names, axesLink)
// nelson.graphics.internal.graphicsLink('delete' | 'sync', id)
// nelson.graphics.internal.graphicsLink('enabled', id, tf), ('targets', id, targets),
// ('properties', id, names) targets = nelson.graphics.internal.graphicsLink('targets', id)
// nelson.graphics.internal.graphicsLink('unlinkaxes', targets)
ArrayOfVector
Nelson::GraphicsGateway::graphics_linkBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 4);
    nargoutcheck(nLhs, 0, 1);
    const std::wstring action = argIn[0].asWideString();
    ArrayOfVector retval;
    if (action == L"create") {
        nargincheck(argIn, 4, 4);
        retval << ArrayOf::doubleScalar(static_cast<double>(createGraphicsLink(
            handlesOf(argIn[1]), namesOf(argIn[2]), argIn[3].asLogicalScalar())));
        return retval;
    }
    if (action == L"unlinkaxes") {
        unlinkAxes(handlesOf(argIn[1]));
        return retval;
    }
    const int64 id = static_cast<int64>(argIn[1].asDoubleScalar());
    if (action == L"delete") {
        deleteGraphicsLink(id);
    } else if (action == L"sync") {
        syncGraphicsLink(id);
    } else if (action == L"enabled" && argIn.size() == 3) {
        setGraphicsLinkEnabled(id, argIn[2].asLogicalScalar());
    } else if (action == L"targets" && argIn.size() == 3) {
        setGraphicsLinkTargets(id, handlesOf(argIn[2]));
    } else if (action == L"targets") {
        retval << graphicsObjectVector(graphicsLinkTargets(id));
    } else if (action == L"properties" && argIn.size() == 3) {
        setGraphicsLinkProperties(id, namesOf(argIn[2]));
    } else {
        Error(L"Unknown graphics link action.");
    }
    return retval;
}
//=============================================================================
static std::vector<int64>
handlesOf(const ArrayOf& value)
{
    std::vector<int64> handles;
    if (!value.isGraphicsObject()) {
        return handles;
    }
    const auto* data = static_cast<const nelson_handle*>(value.dataPointer());
    const indexType count = value.elementCount();
    handles.reserve(count);
    for (indexType k = 0; k < count; ++k) {
        handles.push_back(static_cast<int64>(data[k]));
    }
    return handles;
}
//=============================================================================
static std::vector<std::wstring>
namesOf(const ArrayOf& value)
{
    if (value.isCell()) {
        return value.asWideStringVector(false);
    }
    return { value.asWideString() };
}
//=============================================================================
