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
#include <algorithm>
#include <sstream>
#include <string>
#include <vector>
#include "ArrayOf.hpp"
#include "GOHelpers.hpp"
#include "GOStringProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// A text given as a character vector or matrix, a cell or string array, or numbers (one
// line per number); it reads back in the form it was given.
class GOTextLinesProperty : public GOStringProperty
{
private:
    std::vector<std::wstring> _lines;
    // A character matrix (kept as given) or a vector of numbers reads back as a character matrix.
    bool _asCharacterMatrix = false;
    ArrayOf _givenMatrix;

    ArrayOf
    characterMatrix() const
    {
        size_t columns = 0;
        for (const auto& line : _lines) {
            columns = std::max(columns, line.size());
        }
        const indexType rows = (indexType)_lines.size();
        Dimensions dims(rows, (indexType)columns);
        charType* ptr = (charType*)ArrayOf::allocateArrayOf(NLS_CHAR, dims.elementCount());
        for (indexType i = 0; i < rows; i++) {
            for (indexType j = 0; j < (indexType)columns; j++) {
                ptr[i + j * rows] = j < (indexType)_lines[i].size() ? _lines[i][j] : L' ';
            }
        }
        return ArrayOf(NLS_CHAR, dims, ptr);
    }

    std::wstring
    joinedLines() const
    {
        std::wstringstream stream;
        for (size_t k = 0; k < _lines.size(); ++k) {
            if (k != 0) {
                stream << L"\n";
            }
            stream << _lines[k];
        }
        return stream.str();
    }

public:
    ArrayOf
    get() override
    {
        if (_lines.empty()) {
            return ArrayOf(NLS_CHAR, Dimensions(0, 0), nullptr);
        }
        if (_lines.size() <= 1) {
            return ArrayOf::characterArray(_data);
        }
        if (_asCharacterMatrix) {
            return _givenMatrix.isEmpty() ? characterMatrix() : _givenMatrix;
        }
        Dimensions dims(_lines.size(), 1);
        ArrayOf* elements = (ArrayOf*)ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, _lines.size());
        ArrayOf result = ArrayOf(NLS_CELL_ARRAY, dims, elements);
        for (indexType k = 0; k < dims.elementCount(); k++) {
            elements[k] = ArrayOf::characterArray(_lines[k]);
        }
        return result;
    }

    void
    set(ArrayOf arg) override
    {
        _lines.clear();
        Dimensions dims = arg.dimensions();
        const bool numbers = arg.isNumeric() && !arg.isSparse() && !arg.isEmpty();
        if (numbers && dims.is2D() && dims.rows() > 1 && dims.columns() > 1) {
            // a matrix of numbers leaves no text
            _asCharacterMatrix = false;
            _givenMatrix = ArrayOf();
            _data.clear();
            GOGenericProperty::set(arg);
            return;
        }
        uniformizeStringVector(arg, _lines);
        _asCharacterMatrix = numbers || (arg.isCharacterArray() && dims.rows() > 1);
        _givenMatrix = (_asCharacterMatrix && !numbers) ? arg : ArrayOf();
        _data = joinedLines();
        GOGenericProperty::set(arg);
    }

    void
    data(const std::wstring& m) override
    {
        _lines = { m };
        _asCharacterMatrix = false;
        _givenMatrix = ArrayOf();
        GOStringProperty::data(m);
    }
};
//=============================================================================
} // namespace Nelson
//=============================================================================
