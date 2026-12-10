//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOParameterizedFunctionSurface.hpp"
#include "GOFunctionSurface.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOBrushData.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOScalarPositiveIntegerValueProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static void
setSampledData(GraphicsObject* object, const std::wstring& name, const ArrayOf& value);
//=============================================================================
GOParameterizedFunctionSurface::GOParameterizedFunctionSurface()
{
    // a function plot is not brushed
    unregisterProperty(GO_BRUSH_DATA_PROPERTY_NAME_STR);
    unregisterProperty(GO_BRUSH_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_X_FUNCTION_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_Y_FUNCTION_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_Z_FUNCTION_PROPERTY_NAME_STR);
    registerProperty(new GOScalarPositiveIntegerValueProperty, GO_MESH_DENSITY_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_OFF_STR, GO_PROPERTY_VALUE_ON_STR }),
        GO_SHOW_CONTOURS_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_U_RANGE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_U_RANGE_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_V_RANGE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_V_RANGE_MODE_PROPERTY_NAME_STR);
    setScalarPositiveIntegerValueDefault(GO_MESH_DENSITY_PROPERTY_NAME_STR, 35);
    setRestrictedStringDefault(GO_SHOW_CONTOURS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setTwoVectorDefault(GO_U_RANGE_PROPERTY_NAME_STR, -5, 5);
    setStringDefault(GO_U_RANGE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setTwoVectorDefault(GO_V_RANGE_PROPERTY_NAME_STR, -5, 5);
    setStringDefault(GO_V_RANGE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setRestrictedStringDefault(GO_FACE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_INTERP_STR);
    sortProperties();
}
//=============================================================================
GOParameterizedFunctionSurface::~GOParameterizedFunctionSurface() = default;
//=============================================================================
std::wstring
GOParameterizedFunctionSurface::getType()
{
    return GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_SURFACE_STR;
}
//=============================================================================
void
GOParameterizedFunctionSurface::updateState()
{
    if (hasChanged(GO_U_RANGE_PROPERTY_NAME_STR)) {
        toManual(GO_U_RANGE_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_V_RANGE_PROPERTY_NAME_STR)) {
        toManual(GO_V_RANGE_MODE_PROPERTY_NAME_STR);
    }
    std::vector<std::wstring> samplingProperties
        = { GO_X_FUNCTION_PROPERTY_NAME_STR, GO_Y_FUNCTION_PROPERTY_NAME_STR,
              GO_Z_FUNCTION_PROPERTY_NAME_STR, GO_U_RANGE_PROPERTY_NAME_STR,
              GO_U_RANGE_MODE_PROPERTY_NAME_STR, GO_V_RANGE_PROPERTY_NAME_STR,
              GO_V_RANGE_MODE_PROPERTY_NAME_STR, GO_MESH_DENSITY_PROPERTY_NAME_STR };
    if (hasChanged(samplingProperties)) {
        auto* densityProperty = static_cast<GOScalarPositiveIntegerValueProperty*>(
            findProperty(GO_MESH_DENSITY_PROPERTY_NAME_STR));
        indexType density = static_cast<indexType>(densityProperty->data());
        std::vector<double> urange = findVectorDoubleProperty(GO_U_RANGE_PROPERTY_NAME_STR);
        std::vector<double> vrange = findVectorDoubleProperty(GO_V_RANGE_PROPERTY_NAME_STR);
        if (density >= 2 && urange.size() == 2 && vrange.size() == 2) {
            // u along the columns, v along the rows: the vertices list u slowest
            ArrayOf uData = functionSurfaceGrid(density, urange, true);
            ArrayOf vData = functionSurfaceGrid(density, vrange, false);
            ArrayOf xData = sampleFunctionSurface(
                findArrayOfProperty(GO_X_FUNCTION_PROPERTY_NAME_STR), uData, vData);
            ArrayOf yData = sampleFunctionSurface(
                findArrayOfProperty(GO_Y_FUNCTION_PROPERTY_NAME_STR), uData, vData);
            ArrayOf zData = sampleFunctionSurface(
                findArrayOfProperty(GO_Z_FUNCTION_PROPERTY_NAME_STR), uData, vData);
            if (!xData.isEmpty() && !yData.isEmpty() && !zData.isEmpty()) {
                xData = singlePrecisionValues(xData);
                yData = singlePrecisionValues(yData);
                zData = singlePrecisionValues(zData);
                setSampledData(this, GO_X_DATA_PROPERTY_NAME_STR, xData);
                setSampledData(this, GO_Y_DATA_PROPERTY_NAME_STR, yData);
                setSampledData(this, GO_Z_DATA_PROPERTY_NAME_STR, zData);
                // the vertices come from the functions, not from the grid indices
                toManual(GO_X_DATA_MODE_PROPERTY_NAME_STR);
                toManual(GO_Y_DATA_MODE_PROPERTY_NAME_STR);
                // automatic colours follow the heights
                if (isAuto(GO_C_DATA_MODE_PROPERTY_NAME_STR)) {
                    setSampledData(this, GO_C_DATA_PROPERTY_NAME_STR, zData);
                }
                invalidateGeometry();
            }
        }
        clearChanged(samplingProperties);
    }
    GOSurface::updateState();
}
//=============================================================================
void
GOParameterizedFunctionSurface::paintMe(RenderInterface& gc)
{
    GOSurface::paintMe(gc);
    paintFunctionSurfaceContours(this, gc);
}
//=============================================================================
static void
setSampledData(GraphicsObject* object, const std::wstring& name, const ArrayOf& value)
{
    GOArrayOfProperty* property = static_cast<GOArrayOfProperty*>(object->findProperty(name));
    property->data(value);
    property->clearModified();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
