//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <map>
#include "emptyGraphicsArrayBuiltin.hpp"
#include "GraphicsObject.hpp"
#include "GraphicsObjectFactory.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static std::string
classNameForType(const std::wstring& type);
//=============================================================================
// A 0-by-1 array of the class of a graphics type, as returned by a plotting
// function that draws nothing.
ArrayOfVector
emptyGraphicsArrayBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    Dimensions dims(0, 1);
    ArrayOfVector retval;
    retval << ArrayOf::emptyGraphicsObject(classNameForType(argIn[0].asWideString()), dims);
    return retval;
}
//=============================================================================
// The class name is read once from a throwaway object, then cached.
static std::string
classNameForType(const std::wstring& type)
{
    static std::map<std::wstring, std::string> cache;
    auto found = cache.find(type);
    if (found != cache.end()) {
        return found->second;
    }
    GraphicsObject* fp = newGraphicsObjectForType(type, nullptr, true);
    if (fp == nullptr) {
        Error(L"Nelson:graphics:invalidTypeName", L"Invalid Graphics object type name:%s", type);
    }
    std::string className = fp->getClassName();
    delete fp;
    return cache.emplace(type, className).first->second;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
