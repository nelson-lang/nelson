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
#include <string>
#include "ArrayOf.hpp"
#include "nlsHdf5_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Information about a group, a dataset or a named datatype of an HDF5 file,
// as a scalar struct. An empty location means the root group.
NLSHDF5_IMPEXP ArrayOf
h5Info(const std::wstring& filename, const std::wstring& location);
//=============================================================================
} // namespace Nelson
//=============================================================================
