//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOEdgeAlphaProperty.hpp"
#include "GOPropertyValues.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static const wchar_t* EDGE_ALPHA_DICT[4]
    = { GO_PROPERTY_VALUE_FLAT_STR, GO_PROPERTY_VALUE_INTERP_STR, GO_PROPERTY_VALUE_SCALAR_STR, 0 };
// A surface edge alpha also takes 'texturemap'.
static const wchar_t* EDGE_ALPHA_WITH_TEXTUREMAP_DICT[5]
    = { GO_PROPERTY_VALUE_FLAT_STR, GO_PROPERTY_VALUE_INTERP_STR, GO_PROPERTY_VALUE_TEXTUREMAP_STR,
          GO_PROPERTY_VALUE_SCALAR_STR, 0 };
//=============================================================================
GOEdgeAlphaProperty::GOEdgeAlphaProperty(bool withTexturemap)
    : GORestrictedStringScalarProperty(
          withTexturemap ? EDGE_ALPHA_WITH_TEXTUREMAP_DICT : EDGE_ALPHA_DICT)
{
}
//=============================================================================
} // namespace Nelson
//=============================================================================
