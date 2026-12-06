//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "rendererinfoBuiltin.hpp"
#include "GraphicsRendererInfo.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "GraphicsObject.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static GOFigureHost*
hostOfFigure(GOFigure* figure)
{
    if (figure == nullptr) {
        return nullptr;
    }
    for (const auto& entry : getFigureList()) {
        if (entry.second != nullptr && entry.second->hostFigure() == figure) {
            return entry.second;
        }
    }
    return nullptr;
}
//=============================================================================
// The host that draws the target: the figure itself, or the figure an axes, a chart or any
// other graphics object belongs to.
static GOFigureHost*
hostOfTarget(nelson_handle handle)
{
    if (handle == HANDLE_ROOT_OBJECT || isDeletedGraphicsObject(handle)) {
        Error(L"Nelson:graphics:rendererinfo:invalidTarget",
            L"Expected axes, chart or figure graphics object.");
    }
    if (handle < HANDLE_OFFSET_OBJECT) {
        return getFigure(handle);
    }
    GraphicsObject* object = findGraphicsObject(handle, false);
    GOFigure* figure = object ? object->getParentFigure() : nullptr;
    if (figure == nullptr) {
        Error(L"Nelson:graphics:rendererinfo:invalidTarget",
            L"Expected axes, chart or figure graphics object.");
    }
    return hostOfFigure(figure);
}
//=============================================================================
static ArrayOf
detailsStruct(const GraphicsRendererInfo& info)
{
    if (!info.hasDetails) {
        // no OpenGL or WebGL renderer: nothing to detail
        Dimensions empty(0, 0);
        return ArrayOf::emptyStruct(stringVector(), empty);
    }
    const wstringVector names = { L"HardwareSupportLevel", L"SupportsDepthPeelTransparency",
        L"SupportsAlignVertexCenters", L"SupportsGraphicsSmoothing", L"MaxTextureSize",
        L"MaxFrameBufferSize" };
    ArrayOfVector values;
    values << ArrayOf::characterArray(info.hardwareSupportLevel);
    values << ArrayOf::logicalScalar(info.supportsDepthPeelTransparency);
    values << ArrayOf::logicalScalar(info.supportsAlignVertexCenters);
    values << ArrayOf::logicalScalar(info.supportsGraphicsSmoothing);
    values << ArrayOf::doubleScalar(info.maxTextureSize);
    values << ArrayOf::doubleScalar(info.maxFrameBufferSize);
    return ArrayOf::structScalar(names, values);
}
//=============================================================================
static ArrayOf
rendererInfoStruct(const std::vector<GraphicsRendererInfo>& infos)
{
    const stringVector names
        = { "GraphicsRenderer", "Vendor", "Version", "RendererDevice", "Details" };
    ArrayOfVector renderers;
    ArrayOfVector vendors;
    ArrayOfVector versions;
    ArrayOfVector devices;
    ArrayOfVector details;
    for (const GraphicsRendererInfo& info : infos) {
        renderers << ArrayOf::characterArray(info.graphicsRenderer);
        vendors << ArrayOf::characterArray(info.vendor);
        versions << ArrayOf::characterArray(info.version);
        devices << ArrayOf::characterArray(info.rendererDevice);
        details << detailsStruct(info);
    }
    Dimensions dims(1, infos.size());
    ArrayOf* elements = static_cast<ArrayOf*>(
        ArrayOf::allocateArrayOf(NLS_STRUCT_ARRAY, infos.size(), names, false));
    ArrayOf result(NLS_STRUCT_ARRAY, dims, elements, false, names);
    result.setFieldAsList("GraphicsRenderer", renderers);
    result.setFieldAsList("Vendor", vendors);
    result.setFieldAsList("Version", versions);
    result.setFieldAsList("RendererDevice", devices);
    result.setFieldAsList("Details", details);
    return result;
}
//=============================================================================
// info = rendererinfo()        renderer of the figures of this session
// info = rendererinfo(target)  renderer of each target (axes, chart or figure), 1-by-n
ArrayOfVector
Nelson::GraphicsGateway::rendererinfoBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 1);
    nargoutcheck(nLhs, 0, 1);
    std::vector<GraphicsRendererInfo> infos;
    if (argIn.empty()) {
        infos.push_back(getSessionRendererInfo());
    } else {
        if (!argIn[0].isGraphicsObject() || argIn[0].isEmpty()) {
            Error(L"Nelson:graphics:rendererinfo:invalidTarget",
                L"Expected axes, chart or figure graphics object.");
        }
        const auto* handles = static_cast<const nelson_handle*>(argIn[0].dataPointer());
        const indexType count = argIn[0].elementCount();
        infos.reserve(count);
        for (indexType k = 0; k < count; ++k) {
            infos.push_back(getFigureHostRendererInfo(hostOfTarget(handles[k])));
        }
    }
    ArrayOfVector retval;
    retval << rendererInfoStruct(infos);
    return retval;
}
//=============================================================================
