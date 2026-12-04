//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOAxisDataMap.hpp"
#include "GOAxis.hpp"
#include "GOAxisHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
GOAxisDataMap::GOAxisDataMap(GOAxis* axis)
{
    if (!axis) {
        return;
    }
    static const std::wstring directions[]
        = { GO_X_DIR_PROPERTY_NAME_STR, GO_Y_DIR_PROPERTY_NAME_STR, GO_Z_DIR_PROPERTY_NAME_STR };
    static const std::wstring scales[] = { GO_X_SCALE_PROPERTY_NAME_STR,
        GO_Y_SCALE_PROPERTY_NAME_STR, GO_Z_SCALE_PROPERTY_NAME_STR };
    static const std::wstring limits[]
        = { GO_X_LIM_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR, GO_Z_LIM_PROPERTY_NAME_STR };
    for (int k = 0; k < 3; ++k) {
        m_reverse[k] = axis->stringCheck(directions[k], GO_PROPERTY_VALUE_REVERSE_STR);
        m_log[k] = axis->stringCheck(scales[k], GO_PROPERTY_VALUE_LOG_STR);
        if (m_reverse[k]) {
            std::vector<double> lims = axis->findVectorDoubleProperty(limits[k]);
            if (lims.size() >= 2) {
                m_reverseSum[k]
                    = m_log[k] ? tickLog(lims[0]) + tickLog(lims[1]) : lims[0] + lims[1];
            }
        }
        if (m_reverse[k] || m_log[k]) {
            m_identity = false;
        }
    }
}
//=============================================================================
double
GOAxisDataMap::map(int dimension, double value) const
{
    if (m_log[dimension]) {
        value = tickLog(value);
    }
    return m_reverse[dimension] ? m_reverseSum[dimension] - value : value;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
