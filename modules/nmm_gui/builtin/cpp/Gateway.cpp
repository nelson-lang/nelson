//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NelsonGateway.hpp"
#include "nmm_guiBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"nmm_gui";
//=============================================================================
static const nlsGateway gateway[] = {
    { "nmm_gui", (ptrBuiltin)Nelson::NmmGuiGateway::nmm_guiBuiltin, 0, 3,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "nelson.modules.internal.notify", (ptrBuiltin)Nelson::NmmGuiGateway::nmm_gui_notifyBuiltin, 0,
        2 },
    { "nelson.modules.internal.i18n", (ptrBuiltin)Nelson::NmmGuiGateway::nmm_gui_i18nBuiltin, 1,
        1 },
    { "nelson.modules.internal.updates", (ptrBuiltin)Nelson::NmmGuiGateway::nmm_gui_updatesBuiltin,
        1, 1 },
    { "nelson.modules.internal.prefs", (ptrBuiltin)Nelson::NmmGuiGateway::nmm_gui_prefsBuiltin, 1,
        1 },
};
//=============================================================================
static bool
finishNmmGuiModule(Nelson::Evaluator* eval)
{
    Nelson::NmmGuiGateway::closeNmmGuiWindow();
    return true;
}
//=============================================================================
NLS_GATEWAY_FUNC(gateway)
//=============================================================================
NLS_GATEWAY_REMOVE_EXTENDED(gateway, (void*)finishNmmGuiModule)
//=============================================================================
