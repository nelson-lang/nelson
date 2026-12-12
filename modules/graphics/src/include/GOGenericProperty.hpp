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
#include <vector>
#include <string>
#include "nlsGraphics_exports.h"
#include "ArrayOf.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOGenericProperty
{
    //=============================================================================
private:
    bool modified;
    // set() and get(h) access of the object that holds the property
    bool writableInObject = true;
    bool visibleInObject = true;
    //=============================================================================
public:
    GOGenericProperty() { modified = false; }
    //=============================================================================
    bool
    isWritableInObject() const
    {
        return writableInObject;
    }
    void
    setWritableInObject(bool writable)
    {
        writableInObject = writable;
    }
    bool
    isVisibleInObject() const
    {
        return visibleInObject;
    }
    void
    setVisibleInObject(bool visible)
    {
        visibleInObject = visible;
    }
    //=============================================================================
    virtual ~GOGenericProperty() = default;
    //=============================================================================
    virtual ArrayOf
    get()
        = 0;
    //=============================================================================
    virtual std::wstring
    toWideString()
        = 0;
    //=============================================================================
    virtual void
    set(ArrayOf)
    {
        modified = true;
    }
    //=============================================================================
    // Enumerated choices accepted by set(), used by the one-argument set(h)
    // introspection form. Free-form properties return an empty list. Declared
    // last so the vtable slot is appended and existing slots keep their offsets.
    virtual std::vector<std::wstring>
    getDictionary()
    {
        return {};
    }
    //=============================================================================
    void
    clearModified()
    {
        modified = false;
    }
    //=============================================================================
    bool
    isModified()
    {
        return modified;
    }
    //=============================================================================
    void
    setModified(bool value)
    {
        modified = value;
    }
    //=============================================================================
    void
    forceAsModified()
    {
        modified = false;
    }
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
