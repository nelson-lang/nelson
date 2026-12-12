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
#include "GOStringProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// A table variable named by a chart (XVariable, SizeVariable...): a name reads back as
// text, any other value (index, cell, string array, logical) as given, and an empty text
// that clears a variable as []. An empty text given to a property that names no variable
// keeps its default ''. The checks against the source table are made by the property rules.
class GOVariableProperty : public GOStringProperty
{
    ArrayOf _given;
    bool _held = false;

public:
    ArrayOf
    get() override
    {
        return _held ? _given : GOStringProperty::get();
    }
    //=============================================================================
    void
    set(ArrayOf value) override
    {
        // a value equal to the current one (isequal: '' and [], 1 and true) changes nothing
        if (sameValue(get(), value)) {
            return;
        }
        GOGenericProperty::set(value);
        if (value.isCharacterArray() && value.isEmpty() && !_held && _data.empty()) {
            return;
        }
        _held = false;
        if (value.isCharacterArray() && value.isRowVector() && !value.isEmpty()) {
            _data = value.asWideString();
            return;
        }
        _held = true;
        _data.clear();
        if (value.isCharacterArray() && value.isEmpty()) {
            _given = ArrayOf::empty(0, 0);
            return;
        }
        _given = value;
        if (value.isStringArray() && value.isScalar()) {
            _data = value.asWideString();
        } else if (value.isCell() && value.isScalar()) {
            const ArrayOf* cells = static_cast<const ArrayOf*>(value.dataPointer());
            if (cells[0].isRowVectorCharacterArray()) {
                _data = cells[0].asWideString();
            }
        }
    }
    //=============================================================================
    void
    data(const std::wstring& m) override
    {
        _held = false;
        GOStringProperty::data(m);
    }
    //=============================================================================
    std::wstring
    data() override
    {
        return GOStringProperty::data();
    }
    //=============================================================================
private:
    static bool
    sameValue(const ArrayOf& a, const ArrayOf& b)
    {
        if (!(a.dimensions().equals(b.dimensions()))) {
            return false;
        }
        if (a.isEmpty()) {
            return true;
        }
        const bool aText = a.isStringArray() || a.isCell();
        const bool bText = b.isStringArray() || b.isCell();
        if (aText || bText) {
            if (!(a.isStringArray() || a.isCell() || a.isCharacterArray())
                || !(b.isStringArray() || b.isCell() || b.isCharacterArray())
                || a.isCell() != b.isCell()) {
                return false;
            }
            if (a.isCell()) {
                const ArrayOf* ca = static_cast<const ArrayOf*>(a.dataPointer());
                const ArrayOf* cb = static_cast<const ArrayOf*>(b.dataPointer());
                for (indexType k = 0; k < a.elementCount(); ++k) {
                    if (!sameValue(ca[k], cb[k])) {
                        return false;
                    }
                }
                return true;
            }
            if (a.isCharacterArray() != b.isCharacterArray()) {
                // a string scalar equals the char row vector of its text
                const ArrayOf& text = a.isStringArray() ? a : b;
                return text.isScalar() && a.asWideString() == b.asWideString();
            }
            return a.asWideStringVector(false) == b.asWideStringVector(false);
        }
        if ((!a.isNumeric() && !a.isLogical() && !a.isCharacterArray())
            || (!b.isNumeric() && !b.isLogical() && !b.isCharacterArray()) || a.isComplex()
            || b.isComplex() || a.isSparse() || b.isSparse()) {
            return false;
        }
        ArrayOf da(a);
        ArrayOf db(b);
        da.promoteType(NLS_DOUBLE);
        db.promoteType(NLS_DOUBLE);
        const double* pa = static_cast<const double*>(da.dataPointer());
        const double* pb = static_cast<const double*>(db.dataPointer());
        for (indexType k = 0; k < da.elementCount(); ++k) {
            if (!(pa[k] == pb[k])) {
                return false;
            }
        }
        return true;
    }
};
//=============================================================================
} // namespace Nelson
//=============================================================================
