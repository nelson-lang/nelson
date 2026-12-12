//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
// SPDX-License-Identifier: LGPL-3.0-or-later
//=============================================================================
// nelson.graphics.internal.inspectorModel(object): the property model the property
// inspector shows for one object, built from get(object) and set(object).
//=============================================================================
#include "inspector_modelBuiltin.hpp"
#include "ClassName.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "GOHelpers.hpp"
#include "GORoot.hpp"
#include "GOFiguresManager.hpp"
#include "GraphicsObject.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
#include "OverloadHelpers.hpp"
#include "Context.hpp"
#include "FunctionDef.hpp"
#include "graphics_object_getBuiltin.hpp"
#include "graphics_object_setBuiltin.hpp"
#include <cmath>
#include <iomanip>
#include <sstream>
#include <string>
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static GraphicsObject*
inspectedObject(nelson_handle handle);
//=============================================================================
static ArrayOf
plainValue(GraphicsObject* fp, const std::string& name, const ArrayOf& raw);
//=============================================================================
static std::wstring
numberText(double value);
//=============================================================================
static ArrayOf
displayValue(Evaluator* eval, const ArrayOf& raw);
//=============================================================================
static std::vector<double>
objectSize(Evaluator* eval, const ArrayOf& raw);
//=============================================================================
static bool
isColorValue(const std::wstring& name, const ArrayOf& raw);
//=============================================================================
static ArrayOf
describeProperty(Evaluator* eval, const std::wstring& name, const ArrayOf& raw, bool writable,
    const ArrayOf& choices);
//=============================================================================
static ArrayOf
rowCell(const ArrayOfVector& elements);
//=============================================================================
static ArrayOf
objectLabel(Evaluator* eval, GraphicsObject* fp, const ArrayOf& values);
//=============================================================================
ArrayOfVector
inspector_modelBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    if (!argIn[0].isGraphicsObject() || !argIn[0].isScalar()) {
        Error(L"Nelson:graphics:expectedScalarGraphicsObject", L"Scalar graphics object expected.");
    }
    GraphicsObject* fp = inspectedObject(argIn[0].asGraphicsObjectScalar());
    ArrayOfVector object;
    object << argIn[0];
    const ArrayOf values = graphics_object_getBuiltin(eval, 1, object)[0];
    const ArrayOf settable = graphics_object_setBuiltin(1, object)[0];
    const stringVector names = values.fieldNames();
    ArrayOfVector entries;
    entries.reserve(names.size());
    for (const std::string& name : names) {
        const bool writable = settable.isField(name);
        ArrayOf choices = writable ? settable.field(name) : ArrayOf::emptyCell(Dimensions(0, 0));
        if (!choices.isCell()) {
            choices = ArrayOf::emptyCell(Dimensions(0, 0));
        }
        entries << describeProperty(eval, utf8_to_wstring(name),
            plainValue(fp, name, values.field(name)), writable, choices);
    }
    wstringVector modelNames = { L"handle", L"type", L"label", L"properties" };
    ArrayOfVector modelValues;
    modelValues << ArrayOf::doubleScalar(static_cast<double>(argIn[0].asGraphicsObjectScalar()));
    modelValues << (values.isField("Type")
            ? displayValue(eval, plainValue(fp, "Type", values.field("Type")))
            : ArrayOf::characterArray(fp->getType()));
    modelValues << objectLabel(eval, fp, values);
    modelValues << rowCell(entries);
    ArrayOfVector retval;
    retval << ArrayOf::structScalar(modelNames, modelValues);
    return retval;
}
//=============================================================================
static GraphicsObject*
inspectedObject(nelson_handle handle)
{
    GraphicsObject* fp = nullptr;
    if (handle == HANDLE_ROOT_OBJECT) {
        fp = getGraphicsRootObject();
    } else if (handle >= HANDLE_OFFSET_OBJECT) {
        fp = findGraphicsObject(handle);
    } else {
        fp = static_cast<GraphicsObject*>(findGOFigure(handle));
    }
    if (!fp) {
        Error(L"Nelson:graphics:invalidHandle", L"Invalid handle.");
    }
    return fp;
}
//=============================================================================
// An on/off switch reads as the 'on'/'off' text the object stores.
static ArrayOf
plainValue(GraphicsObject* fp, const std::string& name, const ArrayOf& raw)
{
    if (ClassName(raw) == "nelson.lang.OnOffSwitchState") {
        GOGenericProperty* hp = fp->findProperty(utf8_to_wstring(name), false);
        if (hp != nullptr) {
            return hp->get();
        }
    }
    return raw;
}
//=============================================================================
static std::wstring
numberText(double value)
{
    if (std::isnan(value)) {
        return L"NaN";
    }
    if (std::isinf(value)) {
        return value > 0 ? L"Inf" : L"-Inf";
    }
    if (std::fabs(value) < 1e-12) {
        value = 0;
    }
    std::wostringstream text;
    text << std::fixed
         << std::setprecision(value == std::floor(value) && std::fabs(value) < 1e15 ? 0 : 4)
         << value;
    return text.str();
}
//=============================================================================
// The short text of a value: numbers as written, large or structured values summarised.
static ArrayOf
displayValue(Evaluator* eval, const ArrayOf& raw)
{
    if (raw.isCharacterArray()) {
        return raw;
    }
    if (raw.isStringArray() && raw.isScalar()) {
        return ArrayOf::characterArray(raw.asWideString());
    }
    if (raw.isLogical() && raw.isScalar() && !raw.isClassType()) {
        return ArrayOf::characterArray(raw.asLogicalScalar() ? L"true" : L"false");
    }
    if (raw.isNumeric() && raw.isReal() && !raw.isSparse() && !raw.isEmpty()
        && (raw.isScalar() || (raw.isVector() && raw.elementCount() <= 8))) {
        const std::vector<double> numbers = raw.asDoubleVector();
        if (raw.isScalar()) {
            return ArrayOf::characterArray(numberText(numbers[0]));
        }
        std::wstring text = L"[";
        for (size_t k = 0; k < numbers.size(); ++k) {
            text += (k == 0 ? L"" : L" ") + numberText(numbers[k]);
        }
        return ArrayOf::characterArray(text + L"]");
    }
    if (raw.isEmpty()) {
        return ArrayOf::characterArray(L"[]");
    }
    std::vector<double> dims = objectSize(eval, raw);
    if (dims.empty()) {
        const Dimensions native = raw.dimensions();
        for (indexType k = 0; k < native.length(); ++k) {
            dims.push_back(static_cast<double>(native.at(k)));
        }
    }
    for (double length : dims) {
        if (length == 0) {
            return ArrayOf::characterArray(L"[]");
        }
    }
    std::wstring text = std::to_wstring(static_cast<indexType>(dims[0]));
    for (size_t k = 1; k < dims.size(); ++k) {
        text += L"\u00D7" + std::to_wstring(static_cast<indexType>(dims[k]));
    }
    return ArrayOf::characterArray(text + L" " + utf8_to_wstring(ClassName(raw)));
}
//=============================================================================
// The size of an object (a table, a class) as size gives it; empty when it has none.
static std::vector<double>
objectSize(Evaluator* eval, const ArrayOf& raw)
{
    FunctionDefPtr sizeFunction = nullptr;
    if (!isOverloadObjectType(raw.dataClass()) || eval == nullptr
        || !eval->getContext()->lookupFunction("size", sizeFunction) || sizeFunction == nullptr) {
        return {};
    }
    ArrayOfVector args;
    args << raw;
    ArrayOfVector result = sizeFunction->evaluateFunction(eval, args, 1);
    if (result.empty() || !result[0].isNumeric()) {
        return {};
    }
    return result[0].asDoubleVector();
}
//=============================================================================
static bool
isColorValue(const std::wstring& name, const ArrayOf& raw)
{
    const std::wstring suffix = L"Color";
    if (name.size() < suffix.size()
        || name.compare(name.size() - suffix.size(), suffix.size(), suffix) != 0) {
        return false;
    }
    if (raw.isNumeric() && raw.isReal() && raw.isRowVector() && raw.elementCount() == 3) {
        return true;
    }
    return raw.isCharacterArray() || (raw.isStringArray() && raw.isScalar());
}
//=============================================================================
static ArrayOf
describeProperty(Evaluator* eval, const std::wstring& name, const ArrayOf& raw, bool writable,
    const ArrayOf& choices)
{
    std::wstring kind = L"info";
    ArrayOf value = ArrayOf::empty();
    if (!choices.isEmpty()) {
        kind = L"enum";
        value = displayValue(eval, raw);
    } else if (isColorValue(name, raw)) {
        kind = L"color";
        value = raw;
    } else if (raw.isLogical() && raw.isScalar() && !raw.isClassType()) {
        kind = L"bool";
        value = raw;
    } else if (raw.isNumeric() && raw.isScalar() && raw.isReal()) {
        kind = L"number";
        value = ArrayOf::doubleScalar(raw.asDoubleVector()[0]);
    } else if (raw.isNumeric() && raw.isReal() && raw.isVector() && raw.elementCount() <= 8) {
        kind = L"vector";
        const std::vector<double> numbers = raw.asDoubleVector();
        double* data = static_cast<double*>(
            ArrayOf::allocateArrayOf(NLS_DOUBLE, numbers.size(), stringVector(), false));
        std::copy(numbers.begin(), numbers.end(), data);
        value = ArrayOf(NLS_DOUBLE, Dimensions(1, numbers.size()), data);
    } else if (raw.isCharacterArray() || (raw.isStringArray() && raw.isScalar())) {
        kind = L"text";
        value = raw.isCharacterArray() ? raw : ArrayOf::characterArray(raw.asWideString());
    }
    wstringVector fields = { L"name", L"kind", L"writable", L"display", L"value", L"choices" };
    ArrayOfVector content;
    content << ArrayOf::characterArray(name);
    content << ArrayOf::characterArray(kind);
    content << ArrayOf::logicalScalar(writable);
    content << displayValue(eval, raw);
    content << value;
    content << choices;
    return ArrayOf::structScalar(fields, content);
}
//=============================================================================
static ArrayOf
rowCell(const ArrayOfVector& elements)
{
    ArrayOf* cells = static_cast<ArrayOf*>(
        ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, elements.size(), stringVector(), false));
    for (size_t k = 0; k < elements.size(); ++k) {
        cells[k] = elements[k];
    }
    return ArrayOf(NLS_CELL_ARRAY, Dimensions(1, elements.size()), cells);
}
//=============================================================================
// The name the object browser shows: DisplayName, else Tag, else the type.
static ArrayOf
objectLabel(Evaluator* eval, GraphicsObject* fp, const ArrayOf& values)
{
    for (const char* name : { "DisplayName", "Tag" }) {
        if (values.isField(name)) {
            ArrayOf value = plainValue(fp, name, values.field(name));
            if (!value.isEmpty()) {
                return displayValue(eval, value);
            }
        }
    }
    if (values.isField("Type")) {
        return displayValue(eval, plainValue(fp, "Type", values.field("Type")));
    }
    return ArrayOf::characterArray(fp->getType());
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
