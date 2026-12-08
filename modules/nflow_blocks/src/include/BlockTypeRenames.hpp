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
#include "nlsNflow_blocks_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    // Block types renamed to the de facto standard names (type_renames.json
    // of the NFlow maintenance tools). There are no aliases: an old name is an unknown type,
    // and these functions only turn it into an error that gives the new name.
    //=============================================================================
    // The new type of an old type name ("Gain" -> "Gain"), or "" when the name
    // is not an old type name.
    NLSNFLOW_BLOCKS_IMPEXP std::string
    renamedBlockType(const std::string& oldType);
    //=============================================================================
    // The message for an old type name: "Block type 'gain' was renamed to
    // 'Gain'." (for a merged type, the parameter that selects it is given), or
    // "" when the name is not an old type name.
    NLSNFLOW_BLOCKS_IMPEXP std::string
    renamedBlockTypeMessage(const std::string& oldType);
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
