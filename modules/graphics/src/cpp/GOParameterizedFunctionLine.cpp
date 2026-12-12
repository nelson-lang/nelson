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
#include "GOParameterizedFunctionLine.hpp"
#include "GOFunctionLine.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScalarPositiveIntegerValueProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GOPrivateFunctions.hpp"
#include "Evaluator.hpp"
#include "NelsonConfiguration.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static bool
resampleSpaceCurve(GraphicsObject* object);
//=============================================================================
GOParameterizedFunctionLine::GOParameterizedFunctionLine() : GOLineSeries()
{
    // a function plot is not brushed
    unregisterProperty(GO_BRUSH_DATA_PROPERTY_NAME_STR);
    unregisterProperty(GO_BRUSH_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_X_FUNCTION_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_Y_FUNCTION_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_Z_FUNCTION_PROPERTY_NAME_STR);
    registerProperty(new GOScalarPositiveIntegerValueProperty, GO_MESH_DENSITY_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_T_RANGE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_T_RANGE_MODE_PROPERTY_NAME_STR);
    setScalarPositiveIntegerValueDefault(GO_MESH_DENSITY_PROPERTY_NAME_STR, 15);
    setTwoVectorDefault(GO_T_RANGE_PROPERTY_NAME_STR, -5, 5);
    setStringDefault(GO_T_RANGE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    sortProperties();
}
//=============================================================================
GOParameterizedFunctionLine::~GOParameterizedFunctionLine() = default;
//=============================================================================
std::wstring
GOParameterizedFunctionLine::getType()
{
    return GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_LINE_STR;
}
//=============================================================================
void
GOParameterizedFunctionLine::updateState()
{
    if (hasChanged(GO_T_RANGE_PROPERTY_NAME_STR)) {
        toManual(GO_T_RANGE_MODE_PROPERTY_NAME_STR);
    }
    // A new range or density samples the curve again, unless the data is given too.
    if ((hasChanged(GO_T_RANGE_PROPERTY_NAME_STR) || hasChanged(GO_MESH_DENSITY_PROPERTY_NAME_STR))
        && !hasChanged(GO_X_DATA_PROPERTY_NAME_STR) && !resampleSpaceCurve(this)) {
        ArrayOfVector functions;
        functions << findArrayOfProperty(GO_X_FUNCTION_PROPERTY_NAME_STR);
        functions << findArrayOfProperty(GO_Y_FUNCTION_PROPERTY_NAME_STR);
        ArrayOf xData;
        ArrayOf yData;
        auto* densityProperty = static_cast<GOScalarPositiveIntegerValueProperty*>(
            findProperty(GO_MESH_DENSITY_PROPERTY_NAME_STR));
        if (sampleFunctionLineData(functions,
                findVectorDoubleProperty(GO_T_RANGE_PROPERTY_NAME_STR), densityProperty->data(),
                xData, yData)) {
            findProperty(GO_X_DATA_PROPERTY_NAME_STR)->set(xData);
            findProperty(GO_Y_DATA_PROPERTY_NAME_STR)->set(yData);
        }
    }
    // a curve in the plane lies at z = 0; a curve in space keeps the z of its function
    if (hasChanged(GO_X_DATA_PROPERTY_NAME_STR)
        && !findArrayOfProperty(GO_Z_FUNCTION_PROPERTY_NAME_STR).isFunctionHandle()) {
        setFunctionLineZeroZData(this);
    }
    GOLineSeries::updateState();
    // Line series keep their changed flags: the sampling inputs are consumed here so that
    // a later range or density change is told apart from the data given at creation.
    clearChanged({ GO_T_RANGE_PROPERTY_NAME_STR, GO_MESH_DENSITY_PROPERTY_NAME_STR,
        GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR });
}
//=============================================================================
// a curve in space samples x, y and z again on one grid of t; false for a curve in the plane
static bool
resampleSpaceCurve(GraphicsObject* object)
{
    ArrayOf zFunction = object->findArrayOfProperty(GO_Z_FUNCTION_PROPERTY_NAME_STR);
    if (!zFunction.isFunctionHandle()) {
        return false;
    }
    auto* eval = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    FunctionDefPtr funcDef = nullptr;
    if (!lookupGraphicsPrivateFunction(eval, "fplot3Sample", funcDef)) {
        return true;
    }
    try {
        ArrayOf* cells = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, 3));
        cells[0] = object->findArrayOfProperty(GO_X_FUNCTION_PROPERTY_NAME_STR);
        cells[1] = object->findArrayOfProperty(GO_Y_FUNCTION_PROPERTY_NAME_STR);
        cells[2] = zFunction;
        auto* density = static_cast<GOScalarPositiveIntegerValueProperty*>(
            object->findProperty(GO_MESH_DENSITY_PROPERTY_NAME_STR));
        ArrayOfVector inputs;
        inputs << ArrayOf(NLS_CELL_ARRAY, Dimensions(1, 3), cells);
        inputs << ArrayOf::doubleRowVector(
            object->findVectorDoubleProperty(GO_T_RANGE_PROPERTY_NAME_STR));
        inputs << ArrayOf::doubleScalar(density->data());
        ArrayOfVector outputs = funcDef->evaluateFunction(eval, inputs, 3);
        if (outputs.size() == 3) {
            object->findProperty(GO_X_DATA_PROPERTY_NAME_STR)->set(outputs[0]);
            object->findProperty(GO_Y_DATA_PROPERTY_NAME_STR)->set(outputs[1]);
            object->findProperty(GO_Z_DATA_PROPERTY_NAME_STR)->set(outputs[2]);
        }
    } catch (...) {
    }
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
