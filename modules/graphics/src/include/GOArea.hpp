//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include "nlsGraphics_exports.h"
#include "GOPatch.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOArea : public GOPatch
{
public:
    GOArea();
    ~GOArea() override;
    std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_AREA_STR;
    }
    std::vector<double>
    getLimitsInRange(const std::vector<double>& box, const std::array<bool, 3>& logScale) override;
    void
    updateState() override;
    void
    paintMe(RenderInterface& gc) override;

private:
    void
    paintBrushedFill(RenderInterface& gc);
};
//=============================================================================
} // namespace Nelson
//=============================================================================
