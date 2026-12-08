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
#include "nlsGraphics_exports.h"
#include "GraphicsObject.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOScatterSeries : public GraphicsObject
{
public:
    virtual std::wstring
    getType() override;
    wstringVector
    getVisibleFieldnames() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_SCATTER_STR;
    }

    GOScatterSeries();
    ~GOScatterSeries() override;
    virtual void
    constructProperties();
    virtual void
    setupDefaults();
    void
    updateState() override;
    void
    paintMe(RenderInterface& gc) override;
    // Moves the drawn positions of a scatter-like object by its X/Y/ZJitter properties.
    static void
    applyJitterProperties(GraphicsObject* object, std::vector<double>& xs, std::vector<double>& ys,
        std::vector<double>& zs);
    // Room the X/Y/Z (dimension 0, 1, 2) jitter needs below and above the data: half of
    // the jitter width on the side(s) its direction moves the points to.
    static bool
    jitterLimitMargins(GraphicsObject* object, int dimension, double& below, double& above);
    // True when a jitter property changed since the last update.
    static bool
    jitterPropertiesChanged(GraphicsObject* object);
    std::vector<double>
    getLimits() override;
    std::vector<double>
    getLimitsInRange(const std::vector<double>& box, const std::array<bool, 3>& logScale) override;

private:
    std::vector<double> limits;
    mutable bool limitsDirty = true;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
