//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NativeFileDialog.hpp"
#include "characters_encoding.hpp"
#include <regex>
#if defined(_MSC_VER)
#include <windows.h>
#include <shobjidl.h>
#include <cwctype>
#include <thread>
#pragma comment(lib, "ole32.lib")
#pragma comment(lib, "shell32.lib")
#elif defined(__APPLE__)
#include <cstdlib>
#elif defined(__linux__)
#include <dlfcn.h>
#include <chrono>
#include <condition_variable>
#include <memory>
#include <mutex>
#include <type_traits>
#endif
//=============================================================================
#if defined(__APPLE__)
extern "C" int
nelson_mac_file_dialog(const char* mode, const char* title, const char* directory, const char* name,
    const char* const* extensions, int count, char** selected);
#endif
//=============================================================================
namespace Nelson {
//=============================================================================
// The filters as file patterns ("*.png"), without the ones meaning every file: an
// extension (".png") or the patterns a filter names ("Images (*.png;*.jpg)").
static std::vector<std::wstring>
filePatterns(const std::vector<std::wstring>& filters);
static NativeFileDialogOutcome
systemFileDialog(void* owner, const std::string& mode, const std::wstring& title,
    const std::wstring& directory, const std::wstring& suggestedName,
    const std::vector<std::wstring>& patterns, std::wstring& selected);
//=============================================================================
NativeFileDialogOutcome
nativeFileDialog(void* owner, const std::string& mode, const std::wstring& title,
    const std::wstring& directory, const std::wstring& suggestedName,
    const std::vector<std::wstring>& filters, std::wstring& selected)
{
    if (mode != "open" && mode != "save" && mode != "dir") {
        return NativeFileDialogOutcome::Unavailable;
    }
    const std::vector<std::wstring> patterns
        = mode == "dir" ? std::vector<std::wstring>() : filePatterns(filters);
    return systemFileDialog(owner, mode, title, directory, suggestedName, patterns, selected);
}
//=============================================================================
static std::vector<std::wstring>
filePatterns(const std::vector<std::wstring>& filters)
{
    std::vector<std::wstring> patterns;
    const std::wregex named(L"\\*\\.[^;,\\s()*]+");
    for (const std::wstring& filter : filters) {
        if (filter.find(L'*') != std::wstring::npos) {
            for (std::wsregex_iterator it(filter.begin(), filter.end(), named), end; it != end;
                ++it) {
                patterns.push_back(it->str());
            }
        } else if (!filter.empty()) {
            patterns.push_back(L"*" + (filter[0] == L'.' ? filter : L"." + filter));
        }
    }
    return patterns;
}
//=============================================================================
#if defined(_MSC_VER)
//=============================================================================
static NativeFileDialogOutcome
showWindowsDialog(HWND owner, const std::string& mode, const std::wstring& title,
    const std::wstring& directory, const std::wstring& suggestedName,
    const std::vector<std::wstring>& patterns, std::wstring& selected)
{
    const bool save = mode == "save";
    IFileDialog* dialog = nullptr;
    if (FAILED(CoCreateInstance(save ? CLSID_FileSaveDialog : CLSID_FileOpenDialog, nullptr,
            CLSCTX_INPROC_SERVER, IID_PPV_ARGS(&dialog)))) {
        return NativeFileDialogOutcome::Unavailable;
    }
    FILEOPENDIALOGOPTIONS options = 0;
    dialog->GetOptions(&options);
    options |= FOS_FORCEFILESYSTEM;
    if (mode == "dir") {
        options |= FOS_PICKFOLDERS;
    } else if (save) {
        options |= FOS_OVERWRITEPROMPT;
    } else {
        options |= FOS_FILEMUSTEXIST;
    }
    dialog->SetOptions(options);
    if (!title.empty()) {
        dialog->SetTitle(title.c_str());
    }
    if (mode != "dir") {
        // a filter for each extension, then every file
        std::vector<std::wstring> names;
        std::vector<std::wstring> specPatterns = patterns;
        for (const std::wstring& pattern : patterns) {
            std::wstring name = pattern.substr(2);
            for (wchar_t& c : name) {
                c = static_cast<wchar_t>(std::towupper(c));
            }
            names.push_back(name + L" (" + pattern + L")");
        }
        names.emplace_back(L"*.*");
        specPatterns.emplace_back(L"*.*");
        std::vector<COMDLG_FILTERSPEC> specs;
        for (size_t k = 0; k < names.size(); ++k) {
            specs.push_back({ names[k].c_str(), specPatterns[k].c_str() });
        }
        dialog->SetFileTypes(static_cast<UINT>(specs.size()), specs.data());
        dialog->SetFileTypeIndex(1);
        if (save && !patterns.empty()) {
            dialog->SetDefaultExtension(patterns[0].substr(2).c_str());
        }
    }
    if (save && !suggestedName.empty()) {
        dialog->SetFileName(suggestedName.c_str());
    }
    if (!directory.empty()) {
        IShellItem* folder = nullptr;
        if (SUCCEEDED(
                SHCreateItemFromParsingName(directory.c_str(), nullptr, IID_PPV_ARGS(&folder)))) {
            dialog->SetFolder(folder);
            folder->Release();
        }
    }
    NativeFileDialogOutcome outcome = NativeFileDialogOutcome::Canceled;
    if (SUCCEEDED(dialog->Show(owner))) {
        IShellItem* item = nullptr;
        if (SUCCEEDED(dialog->GetResult(&item))) {
            PWSTR path = nullptr;
            if (SUCCEEDED(item->GetDisplayName(SIGDN_FILESYSPATH, &path)) && path != nullptr) {
                selected = path;
                CoTaskMemFree(path);
                outcome = NativeFileDialogOutcome::Selected;
            }
            item->Release();
        }
    }
    dialog->Release();
    return outcome;
}
//=============================================================================
static NativeFileDialogOutcome
systemFileDialog(void* owner, const std::string& mode, const std::wstring& title,
    const std::wstring& directory, const std::wstring& suggestedName,
    const std::vector<std::wstring>& patterns, std::wstring& selected)
{
    // its own single-threaded apartment: the caller may be a worker thread of
    // another apartment
    NativeFileDialogOutcome outcome = NativeFileDialogOutcome::Unavailable;
    std::thread worker([&]() {
        if (FAILED(CoInitializeEx(nullptr, COINIT_APARTMENTTHREADED | COINIT_DISABLE_OLE1DDE))) {
            return;
        }
        outcome = showWindowsDialog(
            static_cast<HWND>(owner), mode, title, directory, suggestedName, patterns, selected);
        CoUninitialize();
    });
    worker.join();
    return outcome;
}
//=============================================================================
#elif defined(__APPLE__)
//=============================================================================
static NativeFileDialogOutcome
systemFileDialog(void* /*owner*/, const std::string& mode, const std::wstring& title,
    const std::wstring& directory, const std::wstring& suggestedName,
    const std::vector<std::wstring>& patterns, std::wstring& selected)
{
    const std::string utf8Title = wstring_to_utf8(title);
    const std::string utf8Directory = wstring_to_utf8(directory);
    const std::string utf8Name = wstring_to_utf8(suggestedName);
    std::vector<std::string> extensions;
    for (const std::wstring& pattern : patterns) {
        extensions.push_back(wstring_to_utf8(pattern.substr(2)));
    }
    std::vector<const char*> pointers;
    for (const std::string& extension : extensions) {
        pointers.push_back(extension.c_str());
    }
    char* path = nullptr;
    const int outcome
        = nelson_mac_file_dialog(mode.c_str(), utf8Title.c_str(), utf8Directory.c_str(),
            utf8Name.c_str(), pointers.data(), static_cast<int>(pointers.size()), &path);
    if (outcome == 2 && path != nullptr) {
        selected = utf8_to_wstring(path);
        std::free(path);
        return NativeFileDialogOutcome::Selected;
    }
    std::free(path);
    return outcome == 1 ? NativeFileDialogOutcome::Canceled : NativeFileDialogOutcome::Unavailable;
}
//=============================================================================
#elif defined(__linux__)
//=============================================================================
// GTK as the webview windows have loaded it.
struct GtkFileChooserApi
{
    void* (*dialogNew)(const char*, void*, int, const char*, ...) = nullptr;
    void (*setOverwrite)(void*, int) = nullptr;
    int (*setFolder)(void*, const char*) = nullptr;
    void (*setName)(void*, const char*) = nullptr;
    void* (*filterNew)() = nullptr;
    void (*filterPattern)(void*, const char*) = nullptr;
    void (*filterName)(void*, const char*) = nullptr;
    void (*addFilter)(void*, void*) = nullptr;
    int (*run)(void*) = nullptr;
    char* (*filename)(void*) = nullptr;
    void (*destroy)(void*) = nullptr;
    void (*release)(void*) = nullptr;
    unsigned int (*idleAdd)(int (*)(void*), void*) = nullptr;
};
//=============================================================================
struct GtkFileChooserRequest
{
    GtkFileChooserApi api;
    void* owner = nullptr;
    std::string mode;
    std::string title;
    std::string directory;
    std::string name;
    std::vector<std::string> patterns;
    std::mutex mutex;
    std::condition_variable changed;
    bool started = false;
    bool abandoned = false;
    bool done = false;
    NativeFileDialogOutcome outcome = NativeFileDialogOutcome::Canceled;
    std::string selected;
};
//=============================================================================
static bool
loadGtkFileChooser(GtkFileChooserApi& api)
{
    void* gtk = dlopen("libgtk-3.so.0", RTLD_NOW | RTLD_NOLOAD);
    if (gtk == nullptr) {
        return false;
    }
    auto symbol = [gtk](auto& pointer, const char* name) {
        pointer = reinterpret_cast<std::remove_reference_t<decltype(pointer)>>(dlsym(gtk, name));
        return pointer != nullptr;
    };
    return symbol(api.dialogNew, "gtk_file_chooser_dialog_new")
        && symbol(api.setOverwrite, "gtk_file_chooser_set_do_overwrite_confirmation")
        && symbol(api.setFolder, "gtk_file_chooser_set_current_folder")
        && symbol(api.setName, "gtk_file_chooser_set_current_name")
        && symbol(api.filterNew, "gtk_file_filter_new")
        && symbol(api.filterPattern, "gtk_file_filter_add_pattern")
        && symbol(api.filterName, "gtk_file_filter_set_name")
        && symbol(api.addFilter, "gtk_file_chooser_add_filter") && symbol(api.run, "gtk_dialog_run")
        && symbol(api.filename, "gtk_file_chooser_get_filename")
        && symbol(api.destroy, "gtk_widget_destroy") && symbol(api.release, "g_free")
        && symbol(api.idleAdd, "g_idle_add");
}
//=============================================================================
// Runs on the GTK loop: a modal chooser, its answer handed back to the caller.
static int
showGtkDialog(void* data)
{
    auto* holder = static_cast<std::shared_ptr<GtkFileChooserRequest>*>(data);
    std::shared_ptr<GtkFileChooserRequest> request = *holder;
    delete holder;
    {
        std::lock_guard<std::mutex> lock(request->mutex);
        if (request->abandoned) {
            return 0;
        }
        request->started = true;
    }
    request->changed.notify_all();
    const GtkFileChooserApi& api = request->api;
    const bool save = request->mode == "save";
    // GTK_FILE_CHOOSER_ACTION_OPEN, _SAVE, _SELECT_FOLDER; GTK_RESPONSE_CANCEL, _ACCEPT
    const int action = save ? 1 : (request->mode == "dir" ? 2 : 0);
    void* dialog = api.dialogNew(request->title.c_str(), request->owner, action, "_Cancel", -6,
        save ? "_Save" : "_Open", -3, nullptr);
    if (save) {
        api.setOverwrite(dialog, 1);
        if (!request->name.empty()) {
            api.setName(dialog, request->name.c_str());
        }
    }
    if (!request->directory.empty()) {
        api.setFolder(dialog, request->directory.c_str());
    }
    for (const std::string& pattern : request->patterns) {
        void* filter = api.filterNew();
        api.filterPattern(filter, pattern.c_str());
        api.filterName(filter, pattern.c_str());
        api.addFilter(dialog, filter);
    }
    if (!request->patterns.empty()) {
        void* every = api.filterNew();
        api.filterPattern(every, "*");
        api.filterName(every, "*");
        api.addFilter(dialog, every);
    }
    NativeFileDialogOutcome outcome = NativeFileDialogOutcome::Canceled;
    std::string selected;
    if (api.run(dialog) == -3) {
        char* path = api.filename(dialog);
        if (path != nullptr) {
            selected = path;
            api.release(path);
            outcome = NativeFileDialogOutcome::Selected;
        }
    }
    api.destroy(dialog);
    {
        std::lock_guard<std::mutex> lock(request->mutex);
        request->outcome = outcome;
        request->selected = selected;
        request->done = true;
    }
    request->changed.notify_all();
    return 0;
}
//=============================================================================
static NativeFileDialogOutcome
systemFileDialog(void* owner, const std::string& mode, const std::wstring& title,
    const std::wstring& directory, const std::wstring& suggestedName,
    const std::vector<std::wstring>& patterns, std::wstring& selected)
{
    auto request = std::make_shared<GtkFileChooserRequest>();
    if (!loadGtkFileChooser(request->api)) {
        return NativeFileDialogOutcome::Unavailable;
    }
    request->owner = owner;
    request->mode = mode;
    request->title = wstring_to_utf8(title);
    request->directory = wstring_to_utf8(directory);
    request->name = wstring_to_utf8(suggestedName);
    for (const std::wstring& pattern : patterns) {
        request->patterns.push_back(wstring_to_utf8(pattern));
    }
    request->api.idleAdd(showGtkDialog, new std::shared_ptr<GtkFileChooserRequest>(request));
    std::unique_lock<std::mutex> lock(request->mutex);
    // a GTK loop that does not turn: the page draws its own chooser
    if (!request->changed.wait_for(
            lock, std::chrono::seconds(2), [&]() { return request->started; })) {
        request->abandoned = true;
        return NativeFileDialogOutcome::Unavailable;
    }
    request->changed.wait(lock, [&]() { return request->done; });
    if (request->outcome == NativeFileDialogOutcome::Selected) {
        selected = utf8_to_wstring(request->selected);
    }
    return request->outcome;
}
//=============================================================================
#else
//=============================================================================
static NativeFileDialogOutcome
systemFileDialog(void* /*owner*/, const std::string& /*mode*/, const std::wstring& /*title*/,
    const std::wstring& /*directory*/, const std::wstring& /*suggestedName*/,
    const std::vector<std::wstring>& /*patterns*/, std::wstring& /*selected*/)
{
    return NativeFileDialogOutcome::Unavailable;
}
//=============================================================================
#endif
//=============================================================================
} // namespace Nelson
//=============================================================================
