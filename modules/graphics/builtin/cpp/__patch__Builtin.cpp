//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "__patch__Builtin.hpp"
#include "GOColorHelpers.hpp"
#include "GOConstructorHelpers.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "GOPatch.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GraphicsObject.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "StringHelpers.hpp"
#include "axesBuiltin.hpp"
#include "i18n.hpp"
#include "ErrorID.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static void
resolvePatchColorData(
    const ArrayOf& xData, const ArrayOf& cData, ArrayOf& faceVertexCData, bool& perVertex);
//=============================================================================
static bool
isCharacterScalar(const ArrayOf& value)
{
    return value.isRowVectorCharacterArray() || (value.isStringArray() && value.isScalar());
}
//=============================================================================
static std::wstring
toLower(const std::wstring& value)
{
    std::wstring normalized(value);
    StringHelpers::to_lower(normalized);
    return normalized;
}
//=============================================================================
static bool
isPropertyName(const ArrayOf& value)
{
    if (!isCharacterScalar(value)) {
        return false;
    }
    static const std::vector<std::wstring> names = { L"alignvertexcenters", L"alphadatamapping",
        L"ambientstrength", L"annotation", L"backfacelighting", L"beingdeleted", L"busyaction",
        L"buttondownfcn", L"children", L"clipping", L"contextmenu", L"createfcn", L"cdatamapping",
        L"deletefcn", L"diffusestrength", L"displayname", L"edgealpha", L"edgecolor",
        L"edgelighting", L"facelighting", L"facealpha", L"facecolor", L"handlevisibility",
        L"hittest", L"interruptible", L"linestyle", L"linewidth", L"linejoin", L"marker",
        L"markeredgealpha", L"markeredgecolor", L"markerfacealpha", L"markerfacecolor",
        L"markersize", L"parent", L"pickableparts", L"selected", L"selectionhighlight",
        L"seriesindex", L"specularcolorreflectance", L"specularexponent", L"specularstrength",
        L"tag", L"type", L"userdata", L"visible" };
    std::wstring normalized = toLower(value.asWideString());
    return std::find(names.begin(), names.end(), normalized) != names.end();
}
//=============================================================================
static bool
isDataOverrideProperty(const ArrayOf& value)
{
    if (!isCharacterScalar(value)) {
        return false;
    }
    std::wstring name = toLower(value.asWideString());
    return name == L"xdata" || name == L"ydata" || name == L"zdata" || name == L"cdata"
        || name == L"faces" || name == L"vertices" || name == L"facevertexcdata";
}
//=============================================================================
static void
appendProperty(ArrayOfVector& values, const std::wstring& name, const ArrayOf& value)
{
    values << ArrayOf::characterArray(name);
    values << value;
}
//=============================================================================
static ArrayOf
makeDoubleMatrix(indexType rows, indexType columns, const std::vector<double>& values)
{
    double* data = static_cast<double*>(ArrayOf::allocateArrayOf(
        NLS_DOUBLE, static_cast<indexType>(values.size()), stringVector(), false));
    std::copy(values.begin(), values.end(), data);
    return ArrayOf(NLS_DOUBLE, Dimensions(rows, columns), data);
}
//=============================================================================
static ArrayOf
makeDoubleColumn(const std::vector<double>& values)
{
    return makeDoubleMatrix(static_cast<indexType>(values.size()), 1, values);
}
//=============================================================================
static std::vector<double>
columnizedVector(const ArrayOf& value)
{
    return value.asDoubleVector();
}
//=============================================================================
static ArrayOf
normalizedDataArray(const ArrayOf& value)
{
    if (value.isVector()) {
        return makeDoubleColumn(columnizedVector(value));
    }
    return value;
}
//=============================================================================
static void
checkMatchingDataSizes(const ArrayOf& x, const ArrayOf& y, const ArrayOf& z)
{
    bool sameXY = x.is2D() && y.is2D() && x.rows() == y.rows() && x.columns() == y.columns();
    bool sameZ = z.isEmpty() || (z.is2D() && x.rows() == z.rows() && x.columns() == z.columns());
    if (!sameXY || !sameZ) {
        Error("Nelson:dimagree:sizeDataMismatch", "Size of data mismatch.");
    }
}
//=============================================================================
static ArrayOf
makeFaces(const ArrayOf& x)
{
    indexType rows = x.rows();
    indexType columns = x.columns();
    indexType faceRows = (rows == 1) ? 1 : columns;
    indexType faceColumns = (rows == 1) ? columns : rows;
    std::vector<double> values(static_cast<size_t>(faceRows * faceColumns));
    for (indexType faceColumn = 0; faceColumn < faceColumns; faceColumn++) {
        for (indexType faceRow = 0; faceRow < faceRows; faceRow++) {
            double index = (rows == 1) ? static_cast<double>(faceColumn + 1)
                                       : static_cast<double>(faceColumn + faceRow * rows + 1);
            values[faceRow + faceColumn * faceRows] = index;
        }
    }
    return makeDoubleMatrix(faceRows, faceColumns, values);
}
//=============================================================================
static ArrayOf
makeVertices(const ArrayOf& x, const ArrayOf& y, const ArrayOf& z)
{
    // 2-D data keeps two columns, as the reference does; Z adds the third one.
    indexType count = x.elementCount();
    indexType columns = z.isEmpty() ? 2 : 3;
    std::vector<double> xValues = x.asDoubleVector();
    std::vector<double> yValues = y.asDoubleVector();
    std::vector<double> vertices(static_cast<size_t>(count * columns));
    for (indexType k = 0; k < count; k++) {
        vertices[k] = xValues[k];
        vertices[k + count] = yValues[k];
    }
    if (columns == 3) {
        std::vector<double> zValues = z.asDoubleVector();
        for (indexType k = 0; k < count; k++) {
            vertices[k + static_cast<indexType>(2) * count] = zValues[k];
        }
    }
    return makeDoubleMatrix(count, columns, vertices);
}
//=============================================================================
static bool
parseExplicitFaceColor(const ArrayOf& value, ArrayOf& faceColor)
{
    const bool numericTriplet
        = value.isNumeric() && value.is2D() && value.rows() == 1 && value.columns() == 3;
    if (!isCharacterScalar(value) && !numericTriplet) {
        return false;
    }
    if (numericTriplet) {
        for (double component : value.asDoubleVector()) {
            if (!(component >= 0. && component <= 1.)) {
                Error("Nelson:patch:invalidRGBTriplet",
                    "RGB triplet values must be in the range [0 1].");
            }
        }
    }
    if (isCharacterScalar(value) && isPropertyName(value)) {
        return false;
    }
    if (isCharacterScalar(value)) {
        std::wstring color(value.asWideString());
        if (StringHelpers::iequals(color, GO_PROPERTY_VALUE_NONE_STR)) {
            faceColor = ArrayOf::characterArray(GO_PROPERTY_VALUE_NONE_STR);
            return true;
        }
    }
    std::vector<double> rgb;
    if (!ParseColorToRGB(value, rgb)) {
        return false;
    }
    faceColor = ArrayOf::doubleRowVector(rgb);
    return true;
}
//=============================================================================
static bool
parsePatchSignature(const ArrayOfVector& argIn, size_t& firstProperty, int& dataCount,
    bool& explicitFaceColor, ArrayOf& explicitFaceColorValue)
{
    firstProperty = argIn.size();
    dataCount = 0;
    explicitFaceColor = false;
    if (argIn.size() < 2 || !argIn[0].isNumeric() || !argIn[1].isNumeric()) {
        return false;
    }
    if (argIn.size() >= 3) {
        // With a fourth data argument, the third one is Z even when it looks like a color.
        const bool zFollows
            = argIn.size() >= 4 && argIn[2].isNumeric() && !isPropertyName(argIn[3]);
        if (!zFollows && parseExplicitFaceColor(argIn[2], explicitFaceColorValue)) {
            explicitFaceColor = true;
            dataCount = 2;
            firstProperty = 3;
            return ((argIn.size() - firstProperty) % 2) == 0;
        }
        if (isPropertyName(argIn[2])) {
            return false;
        }
        dataCount = 3;
        firstProperty = 3;
    }
    if (argIn.size() >= 4) {
        if (parseExplicitFaceColor(argIn[3], explicitFaceColorValue)) {
            explicitFaceColor = true;
            dataCount = 3;
            firstProperty = 4;
            return ((argIn.size() - firstProperty) % 2) == 0;
        }
        if (isPropertyName(argIn[3])) {
            dataCount = 3;
            firstProperty = 3;
            return ((argIn.size() - firstProperty) % 2) == 0;
        }
        dataCount = 4;
        firstProperty = 4;
    }
    return dataCount == 3 || dataCount == 4;
}
//=============================================================================
static void
appendUserProperties(
    ArrayOfVector& constructorArgs, const ArrayOfVector& argIn, size_t firstProperty)
{
    for (size_t k = firstProperty; k + 1 < argIn.size(); k += 2) {
        if (!isPropertyName(argIn[k]) || isDataOverrideProperty(argIn[k])) {
            Error("Nelson:patch:unsupportedFastPath", "Unsupported patch fast path arguments.");
        }
        constructorArgs << argIn[k];
        constructorArgs << argIn[k + 1];
    }
}
//=============================================================================
static ArrayOfVector
patchFastBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2);
    nargoutcheck(nLhs, 0, 1);

    size_t firstProperty = 0;
    int dataCount = 0;
    bool explicitFaceColor = false;
    ArrayOf explicitFaceColorValue;
    if (!parsePatchSignature(
            argIn, firstProperty, dataCount, explicitFaceColor, explicitFaceColorValue)) {
        Error("Nelson:patch:unsupportedFastPath", "Unsupported patch fast path arguments.");
    }

    ArrayOf xData = normalizedDataArray(argIn[0]);
    ArrayOf yData = normalizedDataArray(argIn[1]);
    ArrayOf zData;
    ArrayOf cData;
    bool haveCData = false;
    if (dataCount == 3 && explicitFaceColor) {
        zData = normalizedDataArray(argIn[2]);
    } else if (dataCount == 3) {
        cData = argIn[2];
        haveCData = true;
    } else if (dataCount == 4) {
        zData = normalizedDataArray(argIn[2]);
        cData = argIn[3];
        haveCData = true;
    }
    checkMatchingDataSizes(xData, yData, zData);

    ArrayOf faces = makeFaces(xData);
    ArrayOf vertices = makeVertices(xData, yData, zData);
    ArrayOf faceVertexCData;
    ArrayOf faceColor;

    // Without color data, CData and FaceVertexCData keep their defaults and auto modes.
    // Indexed color data stays indexed: the renderer maps it through the colormap and
    // CLim when drawing, so the automatic CLim follows the data.
    if (explicitFaceColor) {
        faceColor = explicitFaceColorValue;
    } else if (haveCData) {
        bool perVertex = false;
        resolvePatchColorData(xData, cData, faceVertexCData, perVertex);
        if (cData.isNumeric() && cData.isVector() && !cData.isScalar()) {
            cData = normalizedDataArray(cData);
        } else if (cData.isNumeric() && cData.dimensions().length() == 3
            && cData.dimensions().dimensionLength(0) == 1) {
            Dimensions columnDims(
                std::vector<indexType> { cData.dimensions().dimensionLength(1), 1, 3 });
            cData.reshape(columnDims);
        }
        faceColor = ArrayOf::characterArray(
            perVertex ? GO_PROPERTY_VALUE_INTERP_STR : GO_PROPERTY_VALUE_FLAT_STR);
    } else {
        faceColor = ArrayOf::doubleRowVector(std::vector<double> { 0., 0., 0. });
    }

    ArrayOfVector constructorArgs;
    appendProperty(constructorArgs, GO_X_DATA_PROPERTY_NAME_STR, xData);
    appendProperty(constructorArgs, GO_Y_DATA_PROPERTY_NAME_STR, yData);
    appendProperty(constructorArgs, GO_Z_DATA_PROPERTY_NAME_STR,
        zData.isEmpty() ? ArrayOf::doubleMatrix2d(0, 0) : zData);
    if (haveCData) {
        appendProperty(constructorArgs, GO_C_DATA_PROPERTY_NAME_STR, cData);
    }
    appendProperty(constructorArgs, GO_FACES_PROPERTY_NAME_STR, faces);
    appendProperty(constructorArgs, GO_VERTICES_PROPERTY_NAME_STR, vertices);
    if (haveCData) {
        appendProperty(constructorArgs, GO_FACE_VERTEX_C_DATA_PROPERTY_NAME_STR, faceVertexCData);
    }
    appendProperty(constructorArgs, GO_FACE_COLOR_PROPERTY_NAME_STR, faceColor);
    appendProperty(constructorArgs, GO_EDGE_COLOR_PROPERTY_NAME_STR,
        ArrayOf::doubleRowVector(
            std::vector<double> { 0.129411764705882, 0.129411764705882, 0.129411764705882 }));
    appendProperty(constructorArgs, GO_FACE_ALPHA_PROPERTY_NAME_STR, ArrayOf::doubleScalar(1.));
    appendUserProperties(constructorArgs, argIn, firstProperty);

    ArrayOfVector retval;
    retval << graphicsObjectHandle(GOCommonConstructorHelper(new GOPatch, constructorArgs));
    return retval;
}
//=============================================================================
ArrayOfVector
__patch__Builtin(int nLhs, const ArrayOfVector& argIn)
{
    size_t firstProperty = 0;
    int dataCount = 0;
    bool explicitFaceColor = false;
    ArrayOf explicitFaceColorValue;
    if (argIn.size() >= 3 && argIn[0].isNumeric() && argIn[1].isNumeric()
        && parsePatchSignature(
            argIn, firstProperty, dataCount, explicitFaceColor, explicitFaceColorValue)) {
        return patchFastBuiltin(nLhs, argIn);
    }

    ArrayOfVector retval;
    retval << graphicsObjectHandle(GOCommonConstructorHelper(new GOPatch, argIn));
    return retval;
}
//=============================================================================
static void
resolvePatchColorData(
    const ArrayOf& xData, const ArrayOf& cData, ArrayOf& faceVertexCData, bool& perVertex)
{
    // Faces are the columns of the vertex data: m vertices per face, n faces.
    // One value (or RGB triplet) per face colors flat; one per vertex interpolates.
    perVertex = false;
    faceVertexCData = cData;
    if (!cData.isNumeric() || cData.isEmpty()) {
        return;
    }
    indexType m = xData.rows();
    indexType n = xData.columns();
    indexType vertexCount = m * n;
    Dimensions dims = cData.dimensions();
    const bool trueColor = dims.length() == 3 && dims.dimensionLength(2) == 3;
    if (trueColor) {
        indexType colorCount = dims.dimensionLength(0) * dims.dimensionLength(1);
        if (colorCount != vertexCount && colorCount != n) {
            return;
        }
        perVertex = colorCount == vertexCount && colorCount != n;
        ArrayOf rgb(cData);
        Dimensions rgbDims(colorCount, 3);
        rgb.reshape(rgbDims);
        faceVertexCData = rgb;
        return;
    }
    if (!cData.is2D() || cData.isScalar()) {
        return;
    }
    indexType count = cData.elementCount();
    if (count == vertexCount && count != n) {
        perVertex = true;
        faceVertexCData = makeDoubleColumn(cData.asDoubleVector());
    } else if (count == n && cData.isVector()) {
        faceVertexCData = makeDoubleColumn(cData.asDoubleVector());
    }
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
