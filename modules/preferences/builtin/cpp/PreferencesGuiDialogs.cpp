//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#ifdef WITH_NELSON_GUI_PREFS
//=============================================================================
#include <mutex>
#include "PreferencesGuiDialogs.hpp"
#include "DynamicLibrary.hpp"
#include "NelsonConfiguration.hpp"
//=============================================================================
namespace Nelson::PreferencesGateway {
//=============================================================================
static library_handle
guiLibrary();
//=============================================================================
bool
runUiPreferenceDialog(const UiPreferenceDialogOptions& options, UiPreferenceDialogResult& result)
{
    using PROC_uiPreferenceDialog
        = void (*)(const UiPreferenceDialogOptions*, UiPreferenceDialogResult*);
    library_handle handle = guiLibrary();
    if (handle == nullptr) {
        return false;
    }
    auto dialog = reinterpret_cast<PROC_uiPreferenceDialog>(
        get_function(handle, "uiPreferenceDialogDynamic"));
    if (dialog == nullptr) {
        return false;
    }
    dialog(&options, &result);
    return true;
}
//=============================================================================
bool
showPreferencesPage(const std::wstring& page)
{
    using PROC_showPreferencesDialog = void (*)(const wchar_t*);
    library_handle handle = guiLibrary();
    if (handle == nullptr) {
        return false;
    }
    auto show = reinterpret_cast<PROC_showPreferencesDialog>(
        get_function(handle, "showPreferencesDialogDynamic"));
    if (show == nullptr) {
        return false;
    }
    show(page.c_str());
    return true;
}
//=============================================================================
static library_handle
guiLibrary()
{
    // A failed load is retried on the next dialog.
    static std::mutex guard;
    static library_handle handle = nullptr;
    std::scoped_lock lock(guard);
    if (handle == nullptr) {
        const std::wstring path = NelsonConfiguration::getInstance()->getNelsonLibraryDirectory()
            + L"/libnlsGui" + get_dynamic_library_extensionW();
        handle = load_dynamic_libraryW(path);
    }
    return handle;
}
//=============================================================================
} // namespace Nelson::PreferencesGateway
//=============================================================================
#endif
//=============================================================================
