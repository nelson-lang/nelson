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
#include "ArrayOf.hpp"
#include "nlsRandom_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
NLSRANDOM_IMPEXP std::wstring
RngGetType();
//=============================================================================
NLSRANDOM_IMPEXP void
RngSetSeed(double seed);
//=============================================================================
NLSRANDOM_IMPEXP ArrayOf
RngGetSeed();
//=============================================================================
NLSRANDOM_IMPEXP ArrayOf
RngGetState();
//=============================================================================
NLSRANDOM_IMPEXP void
RngSetDefault();
//=============================================================================
NLSRANDOM_IMPEXP void
RngShuffle();
//=============================================================================
NLSRANDOM_IMPEXP bool
RngSetEngine(double seed, const std::wstring& engineName);
//=============================================================================
NLSRANDOM_IMPEXP void
RngDelete();
//=============================================================================
NLSRANDOM_IMPEXP bool
RngSetState(const ArrayOf& st);
//=============================================================================
// Settings struct (Type, Seed, State) of the current engine, as returned by rng.
NLSRANDOM_IMPEXP ArrayOf
RngGetSettings();
//=============================================================================
// Replaces the current engine by one built from a settings struct.
// An empty State keeps the state computed from the Seed.
NLSRANDOM_IMPEXP void
RngSetSettings(const ArrayOf& settings);
//=============================================================================
// Function and method of the older rand and randn syntaxes. The method values
// are those stored in the settings returned by rng.
enum class RngLegacyStream
{
    Uniform,
    Normal
};
enum class RngLegacyMethod : uint32
{
    Seed = 1,
    State = 2,
    Twister = 3
};
//=============================================================================
// State of one method of rand or randn, without changing the current engine.
NLSRANDOM_IMPEXP ArrayOf
RngGetLegacyState(RngLegacyStream stream, RngLegacyMethod method);
//=============================================================================
// Selects a method for rand or randn from a scalar seed or a state, and makes
// the legacy engine current. The other function is left unchanged. Returns false
// and changes nothing when the value is neither a seed nor a state.
NLSRANDOM_IMPEXP bool
RngSetLegacyState(RngLegacyStream stream, RngLegacyMethod method, const ArrayOf& value);
//=============================================================================
// Installs a private engine built from a settings struct as the current engine
// for the lifetime of the scope. The engine that was current is parked, never
// read nor modified, and reinstated on exit (errors included).
class NLSRANDOM_IMPEXP RngEngineScope
{
public:
    explicit RngEngineScope(const ArrayOf& settings);
    ~RngEngineScope();
    RngEngineScope(const RngEngineScope&) = delete;
    RngEngineScope&
    operator=(const RngEngineScope&)
        = delete;

private:
    void* previousEngine;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
