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
#include <cstdint>
#include <vector>
#include "ArrayOf.hpp"
#include "GOGenericProperty.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOVectorProperty : public GOGenericProperty
{
private:
    bool _finiteOnly = false;
    bool _emptyAsMatrix = false;

protected:
    std::vector<double> _data;

public:
    GOVectorProperty() = default;
    GOVectorProperty(bool finiteOnly);
    GOVectorProperty(bool finiteOnly, bool emptyAsMatrix);
    ~GOVectorProperty() override = default;
    ArrayOf
    get() override;
    void set(ArrayOf) override;
    double&
    operator[](int ndx);
    double&
    at(int ndx);
    std::vector<double>
    data();
    // the values, read in place
    const std::vector<double>&
    values() const
    {
        return _data;
    }
    void
    data(const std::vector<double>& m);
    std::wstring
    toWideString() override;
};
//=============================================================================
// Grows each time the values of any vector property may change: a cache built from
// vector data is valid while it keeps its value.
NLSGRAPHICS_IMPEXP uint64_t
vectorPropertyRevision();
//=============================================================================
} // namespace Nelson
//=============================================================================
