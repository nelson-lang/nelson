//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOBrushData.hpp"
#include "GOFunctionLine.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScalarPositiveIntegerValueProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GOVectorProperty.hpp"
#include "Evaluator.hpp"
#include "FunctionDef.hpp"
#include "NelsonConfiguration.hpp"
#include "GOPrivateFunctions.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static void
resampleFunctionLine(
    GraphicsObject* object, const ArrayOfVector& functions, const std::wstring& rangeName);
//=============================================================================
GOFunctionLine::GOFunctionLine() : GOLineSeries()
{
    // a function plot is not brushed
    unregisterProperty(GO_BRUSH_DATA_PROPERTY_NAME_STR);
    unregisterProperty(GO_BRUSH_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_FUNCTION_PROPERTY_NAME_STR);
    registerProperty(new GOScalarPositiveIntegerValueProperty, GO_MESH_DENSITY_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_X_RANGE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_X_RANGE_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SHOW_POLES_PROPERTY_NAME_STR);
    setScalarPositiveIntegerValueDefault(GO_MESH_DENSITY_PROPERTY_NAME_STR, 23);
    setTwoVectorDefault(GO_X_RANGE_PROPERTY_NAME_STR, -5, 5);
    setStringDefault(GO_X_RANGE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_SHOW_POLES_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    sortProperties();
}
//=============================================================================
GOFunctionLine::~GOFunctionLine() = default;
//=============================================================================
std::wstring
GOFunctionLine::getType()
{
    return GO_PROPERTY_VALUE_FUNCTION_LINE_STR;
}
//=============================================================================
void
GOFunctionLine::updateState()
{
    if (hasChanged(GO_X_RANGE_PROPERTY_NAME_STR)) {
        toManual(GO_X_RANGE_MODE_PROPERTY_NAME_STR);
    }
    // A new range or density samples the function again, unless the data is given too.
    if ((hasChanged(GO_X_RANGE_PROPERTY_NAME_STR) || hasChanged(GO_MESH_DENSITY_PROPERTY_NAME_STR))
        && !hasChanged(GO_X_DATA_PROPERTY_NAME_STR)) {
        ArrayOfVector functions;
        functions << findArrayOfProperty(GO_FUNCTION_PROPERTY_NAME_STR);
        resampleFunctionLine(this, functions, GO_X_RANGE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_X_DATA_PROPERTY_NAME_STR)) {
        setFunctionLineZeroZData(this);
    }
    GOLineSeries::updateState();
    // Line series keep their changed flags: the sampling inputs are consumed here so that
    // a later range or density change is told apart from the data given at creation.
    clearChanged({ GO_X_RANGE_PROPERTY_NAME_STR, GO_MESH_DENSITY_PROPERTY_NAME_STR,
        GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR });
}
//=============================================================================
void
setFunctionLineZeroZData(GraphicsObject* object)
{
    const size_t count = object->findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR).size();
    static_cast<GOVectorProperty*>(object->findProperty(GO_Z_DATA_PROPERTY_NAME_STR))
        ->data(std::vector<double>(count, 0.0));
}
//=============================================================================
bool
sampleFunctionLineData(const ArrayOfVector& functions, const std::vector<double>& range,
    double meshDensity, ArrayOf& xData, ArrayOf& yData)
{
    auto* eval = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    FunctionDefPtr funcDef = nullptr;
    if (range.size() != 2 || !lookupGraphicsPrivateFunction(eval, "fplotSample", funcDef)) {
        return false;
    }
    try {
        ArrayOf* cells
            = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, functions.size()));
        for (size_t k = 0; k < functions.size(); ++k) {
            cells[k] = functions[k];
        }
        ArrayOfVector inputs;
        inputs << ArrayOf(NLS_CELL_ARRAY, Dimensions(1, functions.size()), cells);
        inputs << ArrayOf::doubleRowVector(range);
        inputs << ArrayOf::doubleScalar(meshDensity);
        ArrayOfVector outputs = funcDef->evaluateFunction(eval, inputs, 2);
        if (outputs.size() < 2) {
            return false;
        }
        xData = outputs[0];
        yData = outputs[1];
        return true;
    } catch (...) {
        return false;
    }
}
//=============================================================================
static void
resampleFunctionLine(
    GraphicsObject* object, const ArrayOfVector& functions, const std::wstring& rangeName)
{
    auto* densityProperty = static_cast<GOScalarPositiveIntegerValueProperty*>(
        object->findProperty(GO_MESH_DENSITY_PROPERTY_NAME_STR));
    ArrayOf xData;
    ArrayOf yData;
    if (!sampleFunctionLineData(functions, object->findVectorDoubleProperty(rangeName),
            densityProperty->data(), xData, yData)) {
        return;
    }
    object->findProperty(GO_X_DATA_PROPERTY_NAME_STR)->set(xData);
    object->findProperty(GO_Y_DATA_PROPERTY_NAME_STR)->set(yData);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
