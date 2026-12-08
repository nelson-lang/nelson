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
#include <map>
#include <string>
#include "nlsGraphics_exports.h"
#include "GOAxis.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Polar axes object (class 'polaraxes'). Reuses GOAxis in polar mode and adds the
// polar properties (ThetaDir, ThetaZeroLocation, RColor, ThetaColor,
// RAxisLocation, grid/tick controls, ...). getType() stays the inherited "axes"
// so isType() behaves as for polar-mode axes; the Type property reads
// "polaraxes" (set in GOAxis::updateState) and getClassName() reports the polar
// class.
class NLSGRAPHICS_IMPEXP GOPolarAxes : public GOAxis
{
public:
    //=============================================================================
    GOPolarAxes();
    //=============================================================================
    ~GOPolarAxes() override;
    //=============================================================================
    std::string
    getClassName() override;
    //=============================================================================
    void
    updateState() override;
    //=============================================================================
    // Pushes an edit of the ThetaAxis or RAxis ruler to the matching polar axes property.
    void
    applyPolarRulerProperty(int axisKind, const std::wstring& rulerProperty, const ArrayOf& value);
    //=============================================================================
private:
    //=============================================================================
    // Screen angle (degrees) of the r labels, kept when the theta orientation changes.
    double m_rAxisScreenAngle = 80.;
    //=============================================================================
    // Values of the polar axes FontAngle, FontWeight and LineWidth last given to both
    // rulers: a ruler keeps its own value until the polar axes one changes.
    std::map<std::wstring, std::wstring> m_rulerSharedValues;
    //=============================================================================
    void
    ensurePolarRuler(const wchar_t* propName, int axisKind);
    //=============================================================================
    // Copies the polar axes state the ruler of propName views.
    void
    syncPolarRuler(const wchar_t* propName, int axisKind);
    //=============================================================================
    void
    constructPolarProperties();
    //=============================================================================
    void
    setupPolarDefaults();
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
