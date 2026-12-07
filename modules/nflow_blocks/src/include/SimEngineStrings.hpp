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
// String signals (SigType::String). A string signal element carries an
// interned id in the double lane: equal texts share one id, id 0 is the empty
// string. The table lives for the duration of a simulation run: it is cleared
// when a run starts while no other run is active, so ids are only meaningful
// inside the run that produced them (the result JSON carries the texts).
//=============================================================================
namespace Nelson {
namespace NFlow {
    //=============================================================================
    // Returns the id of `text`, adding it to the table when new.
    NLSNFLOW_BLOCKS_IMPEXP double
    internString(const std::string& text);
    //=============================================================================
    // Returns the text of `id` (the empty string for an unknown or invalid id).
    NLSNFLOW_BLOCKS_IMPEXP std::string
    stringOf(double id);
    //=============================================================================
    // Number of interned texts (id 0 included).
    NLSNFLOW_BLOCKS_IMPEXP size_t
    stringTableSize();
    //=============================================================================
    // Run scope: the first active scope clears the table.
    class NLSNFLOW_BLOCKS_IMPEXP StringTableScope
    {
    public:
        StringTableScope();
        ~StringTableScope();
        StringTableScope(const StringTableScope&) = delete;
        StringTableScope&
        operator=(const StringTableScope&)
            = delete;
    };
    //=============================================================================
} // namespace NFlow
} // namespace Nelson
//=============================================================================
