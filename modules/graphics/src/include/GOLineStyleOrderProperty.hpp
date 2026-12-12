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
#include "GOStringVectorProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// LineStyleOrder: each entry is a line style, a marker, or a line style then a marker
// ('-', 'o', '--*'). A color or 'none' is refused.
class GOLineStyleOrderProperty : public GOStringVectorProperty
{
public:
    GOLineStyleOrderProperty() = default;
    ~GOLineStyleOrderProperty() override = default;
    void set(ArrayOf) override;
};
//=============================================================================
// Splits an entry into its line style and its marker ('' when absent); false when the
// entry is not valid.
bool
splitLineStyleOrderEntry(const std::wstring& entry, std::wstring& style, std::wstring& marker);
//=============================================================================
} // namespace Nelson
//=============================================================================
