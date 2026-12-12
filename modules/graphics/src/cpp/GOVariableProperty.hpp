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
            ArrayOf* cells = (ArrayOf*)value.dataPointer();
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
};
//=============================================================================
} // namespace Nelson
//=============================================================================
