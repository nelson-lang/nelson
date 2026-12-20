//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "EmptyHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
Dimensions
emptyDimensionsHelper(Dimensions& dims, indexType dim)
{
    Dimensions dimsOut(dims);
    if (dims.length() == 2) {
        switch (dim) {
        case 0: {
            dimsOut[0] = 1;
            if (dims[0] == 0 && dims[1] == 0) {
                dimsOut[1] = 1;
            } else {
                if (dims[0] == 1) {
                    dimsOut[1] = 1;
                }
            }
        } break;
        case 1: {
            dimsOut[0] = 1;
            if (dims[0] == 0 && dims[1] == 0) {
                dimsOut[1] = 0;
            }
        } break;
        case 2: {
            if (dims[0] == 0 && dims[1] == 0) {
                dimsOut[0] = 0;
            } else {
                dimsOut[0] = dims.at(0);
            }
            dimsOut[1] = 1;
        } break;
        default: {
            if (dims[0] == 0 && dims[1] == 0) {
                dimsOut[0] = 0;
                dimsOut[1] = 0;
            }
        } break;
        }
        return dimsOut;
    }
    if (dim != 0) {
        const indexType axis = dim - 1;
        if (axis < dims.length() && dims[axis] != 1) {
            dimsOut[axis] = 1;
            dimsOut.simplify();
        }
        return dimsOut;
    }
    for (indexType axis = 0; axis < dims.length(); axis++) {
        if (dims.dimensionLength(axis) != 1) {
            dimsOut[axis] = 1;
            break;
        }
    }
    return dimsOut;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
