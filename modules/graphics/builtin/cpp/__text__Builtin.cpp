//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "__text__Builtin.hpp"
#include "GOHelpers.hpp"
#include "GOConstructorHelpers.hpp"
#include "GOText.hpp"
#include "GOAxis.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static const double UI_AXES_TEXT_FONT_SIZE = 12.;
//=============================================================================
static bool
hasNameValue(GOText* text, const ArrayOfVector& argIn, const std::wstring& name);
//=============================================================================
ArrayOfVector
__text__Builtin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    GOText* text = new GOText;
    go_handle handle = GOCommonConstructorHelper(text, argIn);
    // A text of a uiaxes is in pixels, like its axes, unless it comes with its font units.
    GOAxis* axis = text->getParentAxis();
    if (axis && axis->usesUiAxesLayout()
        && !hasNameValue(text, argIn, GO_FONT_UNITS_PROPERTY_NAME_STR)) {
        text->setRestrictedStringDefault(
            GO_FONT_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR);
        if (!hasNameValue(text, argIn, GO_FONT_SIZE_PROPERTY_NAME_STR)) {
            text->setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, UI_AXES_TEXT_FONT_SIZE);
        }
        // Marking the modes too keeps them as they are.
        for (const wchar_t* name :
            { GO_FONT_UNITS_MODE_PROPERTY_NAME_STR, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR }) {
            text->findProperty(name)->setModified(true);
        }
        text->updateState();
    }
    retval << graphicsObjectHandle(handle);
    return retval;
}
//=============================================================================
bool
hasNameValue(GOText* text, const ArrayOfVector& argIn, const std::wstring& name)
{
    for (size_t k = 0; k + 1 < argIn.size(); k += 2) {
        if ((argIn[k].isRowVectorCharacterArray() || argIn[k].isScalarStringArray())
            && text->resolvePartialPropertyName(argIn[k].asWideString()) == name) {
            return true;
        }
    }
    return false;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
