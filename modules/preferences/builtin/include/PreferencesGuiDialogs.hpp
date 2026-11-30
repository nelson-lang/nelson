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
#ifdef WITH_NELSON_GUI_PREFS
//=============================================================================
#include <string>
#include "GuiDialogs.hpp"
//=============================================================================
namespace Nelson::PreferencesGateway {
//=============================================================================
// The GUI library is loaded on the first dialog only, so a session that never
// shows one does not load it. Both return false when it cannot be loaded.
bool
runUiPreferenceDialog(const UiPreferenceDialogOptions& options, UiPreferenceDialogResult& result);
//=============================================================================
bool
showPreferencesPage(const std::wstring& page);
//=============================================================================
} // namespace Nelson::PreferencesGateway
//=============================================================================
#endif
//=============================================================================
