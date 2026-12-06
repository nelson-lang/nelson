//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "__web_renderer_info__Builtin.hpp"
#include "GraphicsRendererInfo.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static std::wstring
textField(const ArrayOf& st, const std::string& name)
{
    if (!st.isField(name)) {
        return std::wstring();
    }
    ArrayOf value = st.field(name);
    if (!value.isRowVectorCharacterArray() && !value.isStringArray()) {
        if (value.isEmpty()) {
            return std::wstring();
        }
        Error(L"Nelson:graphics:__web_renderer_info__:invalidField",
            L"Expected text in renderer information field.");
    }
    return value.isEmpty() ? std::wstring() : value.asWideString();
}
//=============================================================================
static double
numberField(const ArrayOf& st, const std::string& name)
{
    if (!st.isField(name)) {
        return 0;
    }
    ArrayOf value = st.field(name);
    return value.isEmpty() ? 0 : value.asDoubleScalar();
}
//=============================================================================
static bool
logicalField(const ArrayOf& st, const std::string& name)
{
    if (!st.isField(name)) {
        return false;
    }
    ArrayOf value = st.field(name);
    return !value.isEmpty() && value.asLogicalScalar();
}
//=============================================================================
// __web_renderer_info__(info): the web page (WebAssembly) reports the renderer that draws
// the figures, as a structure shaped like the output of rendererinfo. Also restores a
// structure saved from rendererinfo.
ArrayOfVector
Nelson::GraphicsGateway::__web_renderer_info__Builtin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 0);
    const ArrayOf& st = argIn[0];
    if (!st.isStruct() || !st.isScalar()) {
        Error(L"Nelson:graphics:__web_renderer_info__:expectedStruct",
            L"Expected a scalar structure.");
    }
    GraphicsRendererInfo info;
    const std::wstring renderer = textField(st, "GraphicsRenderer");
    info.graphicsRenderer = renderer.empty() ? L"None" : renderer;
    info.vendor = textField(st, "Vendor");
    info.version = textField(st, "Version");
    info.rendererDevice = textField(st, "RendererDevice");
    if (st.isField("Details")) {
        ArrayOf details = st.field("Details");
        if (details.isStruct() && details.isScalar() && details.isField("HardwareSupportLevel")) {
            info.hasDetails = true;
            const std::wstring level = textField(details, "HardwareSupportLevel");
            info.hardwareSupportLevel = level.empty() ? L"None" : level;
            info.supportsDepthPeelTransparency
                = logicalField(details, "SupportsDepthPeelTransparency");
            info.supportsAlignVertexCenters = logicalField(details, "SupportsAlignVertexCenters");
            info.supportsGraphicsSmoothing = logicalField(details, "SupportsGraphicsSmoothing");
            info.maxTextureSize = numberField(details, "MaxTextureSize");
            info.maxFrameBufferSize = numberField(details, "MaxFrameBufferSize");
        }
    }
    setWebClientRendererInfo(info);
    return {};
}
//=============================================================================
