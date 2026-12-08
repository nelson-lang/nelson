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
#include "GOGroup.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOScatterHistogram : public GOGroup
{
public:
    GOScatterHistogram();
    ~GOScatterHistogram() override = default;
    std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_SCATTER_HISTOGRAM_STR;
    }
    void
    updateState() override;

private:
    // a FontSize given to the chart holds; else it follows the size of the figure
    bool m_fontSizeManual = false;
    // figure size of the last layout: a new one lays the chart out again
    int m_layoutFigureWidth = 0;
    int m_layoutFigureHeight = 0;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
