//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nlsBuildConfig.h"
#include "omp_for_loop.hpp"
#include <algorithm>
#include <limits>
#include "GOVectorProperty.hpp"
#include "GOFixedVectorProperty.hpp"
#include "GOPropertyValidators.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static uint64_t revisionCounter = 0;
//=============================================================================
uint64_t
vectorPropertyRevision()
{
    return revisionCounter;
}
//=============================================================================
// Data vectors count; the fixed-size ones (positions, colors, scalars) change much more
// often and hold no data.
static void
bumpRevision(GOVectorProperty* property)
{
    if (dynamic_cast<GOFixedVectorProperty*>(property) == nullptr) {
        ++revisionCounter;
    }
}
//=============================================================================
GOVectorProperty::GOVectorProperty(bool finiteOnly) { _finiteOnly = finiteOnly; }
//=============================================================================
GOVectorProperty::GOVectorProperty(bool finiteOnly, bool emptyAsMatrix)
{
    _finiteOnly = finiteOnly;
    _emptyAsMatrix = emptyAsMatrix;
}
//=============================================================================
ArrayOf
GOVectorProperty::get()
{
    if (_data.empty() && _emptyAsMatrix) {
        return ArrayOf::empty(Dimensions(0, 0));
    }
    ArrayOf ret(ArrayOf::doubleRowVector(_data.size()));
    double* dp = (double*)ret.readWriteDataPointer();
    // a plain copy: one thread reaches the memory bandwidth
    std::copy(_data.begin(), _data.end(), dp);
    return ret;
}
//=============================================================================
void
GOVectorProperty::set(ArrayOf num)
{
    bumpRevision(this);
    checkRealNumericPropertyValue(num);
    if (_finiteOnly) {
        ArrayOf asDouble(num);
        asDouble.promoteType(NLS_DOUBLE);
        const double* dp = (const double*)asDouble.dataPointer();
        for (indexType i = 0; i < asDouble.elementCount(); i++) {
            if (!std::isfinite(dp[i])) {
                Error(L"Nelson:graphics:expectedFinite", L"Finite value expected.");
            }
        }
        _data.assign(dp, dp + asDouble.elementCount());
        GOGenericProperty::set(num);
    } else {
        GOGenericProperty::set(num);
        num.promoteType(NLS_DOUBLE);
        const double* dp = (const double*)num.dataPointer();
        _data.assign(dp, dp + num.elementCount());
    }
}
//=============================================================================
double&
GOVectorProperty::at(int ndx)
{
    bumpRevision(this);
    if (_data.size() <= ndx) {
        _data.resize(ndx + 1);
        _data[ndx] = 0.;
    }
    return _data[ndx];
}
//=============================================================================
double&
GOVectorProperty::operator[](int ndx)
{
    return at(ndx);
}
//=============================================================================
std::vector<double>
GOVectorProperty::data()
{
    return _data;
}
//=============================================================================
void
GOVectorProperty::data(const std::vector<double>& m)
{
    bumpRevision(this);
    if (_finiteOnly) {
        for (auto v : m) {
            if (!std::isfinite(v)) {
                Error(L"Nelson:graphics:expectedFinite", L"Finite value expected.");
            }
        }
    }
    _data = m;
}
//=============================================================================
std::wstring
GOVectorProperty::toWideString()
{
    if (_data.size() == 0) {
        return L"[]";
    }
    if (_data.size() == 1) {
        if (std::fabs((double)(int)(_data[0]) - _data[0])
            < std::numeric_limits<double>::epsilon()) {
            return std::to_wstring((int)_data[0]);
        }
        return std::to_wstring(_data[0]);
    }
    std::wstring msg;
    if (_data.size() > 5) {
        msg = L"[";
        for (size_t k = 0; k < 5; k++) {
            if (std::fabs((double)(int)(_data[k]) - _data[k])
                < std::numeric_limits<double>::epsilon()) {
                msg = msg + std::to_wstring((int)_data[k]);
            } else {
                msg = msg + std::to_wstring(_data[k]);
            }
            if (k < _data.size() - 1) {
                msg = msg + L" ";
            }
        }
        msg = msg + L"... ]";
        msg = msg + L" (1\u00D7" + std::to_wstring(_data.size()) + L" double)";
    } else {
        msg = L"[";
        for (size_t k = 0; k < _data.size(); k++) {
            if (std::fabs((double)(int)(_data[k]) - _data[k])
                < std::numeric_limits<double>::epsilon()) {
                msg = msg + std::to_wstring((int)_data[k]);
            } else {
                msg = msg + std::to_wstring(_data[k]);
            }
            if (k < _data.size() - 1) {
                msg = msg + L" ";
            }
        }
        msg = msg + L"]";
    }
    return msg;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
