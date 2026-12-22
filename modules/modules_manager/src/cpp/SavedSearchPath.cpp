//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <filesystem>
#include <fstream>
#include <sstream>
#include <system_error>
#include <nlohmann/json.hpp>
#include "SavedSearchPath.hpp"
#include "FileSystemWrapper.hpp"
#include "ModulesManager.hpp"
#include "NelsonConfiguration.hpp"
#include "PathFunctionIndexerManager.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static wstringVector
moduleFunctionFolders();
//=============================================================================
static bool
isModuleFolder(const std::wstring& folder, const wstringVector& moduleFolders);
//=============================================================================
static bool
isSameFolder(const std::wstring& folder1, const std::wstring& folder2);
//=============================================================================
static wstringVector
searchPathWithoutUserPath();
//=============================================================================
static bool
writeTextFile(const std::filesystem::path& filename, const std::string& text);
//=============================================================================
static std::string
functionNameFromFilename(const std::wstring& filename);
//=============================================================================
static std::string
toCellLiteral(const wstringVector& folders);
//=============================================================================
static std::vector<std::string>
toUtf8(const wstringVector& folders);
//=============================================================================
static wstringVector
toWide(const nlohmann::json& folders);
//=============================================================================
std::wstring
getSavedSearchPathFilename()
{
    const std::wstring preferences
        = NelsonConfiguration::getInstance()->getNelsonPreferencesDirectory();
    return preferences.empty() ? std::wstring() : preferences + L"/searchpath.conf";
}
//=============================================================================
UserSearchPath
getUserSearchPath()
{
    const wstringVector moduleFolders = moduleFunctionFolders();
    const wstringVector folders = searchPathWithoutUserPath();
    std::vector<bool> fromModule;
    fromModule.reserve(folders.size());
    for (const auto& folder : folders) {
        fromModule.push_back(isModuleFolder(folder, moduleFolders));
    }
    const size_t lastModule = static_cast<size_t>(
        std::find(fromModule.rbegin(), fromModule.rend(), true).base() - fromModule.begin());
    // Without any module folder on the path, everything goes first.
    const size_t firstCount = lastModule == 0 ? folders.size() : lastModule;
    UserSearchPath userSearchPath;
    for (size_t k = 0; k < folders.size(); ++k) {
        if (!fromModule[k]) {
            (k < firstCount ? userSearchPath.first : userSearchPath.last).push_back(folders[k]);
        }
    }
    return userSearchPath;
}
//=============================================================================
SavedPathStatus
readSavedSearchPath(UserSearchPath& userSearchPath)
{
    userSearchPath = {};
    const std::wstring filename = getSavedSearchPathFilename();
    if (filename.empty()) {
        return SavedPathStatus::NotSaved;
    }
    std::ifstream file(std::filesystem::path(FileSystemWrapper::Path(filename).native()));
    if (!file.is_open()) {
        return SavedPathStatus::NotSaved;
    }
    try {
        const nlohmann::json data = nlohmann::json::parse(file);
        UserSearchPath saved;
        saved.first = toWide(data.at("first"));
        saved.last = toWide(data.at("last"));
        userSearchPath = std::move(saved);
    } catch (const nlohmann::json::exception&) {
        return SavedPathStatus::Invalid;
    }
    return SavedPathStatus::Loaded;
}
//=============================================================================
bool
writeSavedSearchPath(const UserSearchPath& userSearchPath)
{
    const std::wstring filename = getSavedSearchPathFilename();
    if (filename.empty()) {
        return false;
    }
    std::string text;
    try {
        nlohmann::json data;
        data["first"] = toUtf8(userSearchPath.first);
        data["last"] = toUtf8(userSearchPath.last);
        text = data.dump(2) + "\n";
    } catch (const nlohmann::json::exception&) {
        return false;
    }
    // Replaced in one step: a session that starts meanwhile never reads half a file.
    const std::filesystem::path target(FileSystemWrapper::Path(filename).native());
    std::filesystem::path temporary(target);
    temporary += ".tmp";
    std::error_code errorCode;
    if (writeTextFile(temporary, text)) {
        std::filesystem::rename(temporary, target, errorCode);
        if (!errorCode) {
            return true;
        }
    }
    std::filesystem::remove(temporary, errorCode);
    return false;
}
//=============================================================================
bool
writeSearchPathFunction(const std::wstring& filename, const UserSearchPath& userSearchPath)
{
    std::ostringstream text;
    text << "function p = " << functionNameFromFilename(filename) << "()\n"
         << "  % Search path written by savepath: use path(p) to apply it.\n"
         << "  % The folders of the Nelson modules are added between the two lists.\n"
         << "  first = " << toCellLiteral(userSearchPath.first) << ";\n"
         << "  last = " << toCellLiteral(userSearchPath.last) << ";\n"
         << "  p = builtin('pathdef', first, last);\n"
         << "end\n";
    if (!writeTextFile(
            std::filesystem::path(FileSystemWrapper::Path(filename).native()), text.str())) {
        return false;
    }
    PathFunctionIndexerManager::getInstance()->notifyFileWritten(filename);
    return true;
}
//=============================================================================
wstringVector
applyUserSearchPath(const UserSearchPath& userSearchPath)
{
    auto* manager = PathFunctionIndexerManager::getInstance();
    const std::wstring userPath = manager->getUserPath();
    wstringVector missing;
    auto existing = [&](const wstringVector& folders) {
        wstringVector result;
        for (const auto& folder : folders) {
            if (!FileSystemWrapper::Path::is_directory(folder)) {
                missing.push_back(folder);
            } else if (!isSameFolder(folder, userPath)) {
                result.push_back(folder);
            }
        }
        return result;
    };
    const wstringVector first = existing(userSearchPath.first);
    const wstringVector last = existing(userSearchPath.last);
    manager->addPaths(wstringVector(first.rbegin(), first.rend()), true, false);
    manager->addPaths(last, false, false);
    return missing;
}
//=============================================================================
std::wstring
composeSearchPath(const UserSearchPath& userSearchPath)
{
    const std::wstring userPath = PathFunctionIndexerManager::getInstance()->getUserPath();
    const wstringVector moduleFolders = moduleFunctionFolders();
    std::wstring result = userPath;
    auto append = [&](const std::wstring& folder) {
        if (!folder.empty() && !isSameFolder(folder, userPath)) {
#ifdef _MSC_VER
            result += (result.empty() ? L"" : L";") + folder;
#else
            result += (result.empty() ? L"" : L":") + folder;
#endif
        }
    };
    std::for_each(userSearchPath.first.begin(), userSearchPath.first.end(), append);
    for (const auto& folder : searchPathWithoutUserPath()) {
        if (isModuleFolder(folder, moduleFolders)) {
            append(folder);
        }
    }
    std::for_each(userSearchPath.last.begin(), userSearchPath.last.end(), append);
    return result;
}
//=============================================================================
static wstringVector
moduleFunctionFolders()
{
    wstringVector folders;
    for (const auto& root : ModulesManager::Instance().getModulesPathList(false)) {
        const std::wstring folder = root + L"/functions";
        if (FileSystemWrapper::Path::is_directory(folder)) {
            folders.push_back(FileSystemWrapper::Path::normalize(folder));
        }
    }
    return folders;
}
//=============================================================================
static bool
isModuleFolder(const std::wstring& folder, const wstringVector& moduleFolders)
{
    // A module can also add subfolders of its functions folder.
    const bool inside = std::any_of(
        moduleFolders.begin(), moduleFolders.end(), [&folder](const std::wstring& moduleFolder) {
            return folder == moduleFolder || folder.rfind(moduleFolder + L"/", 0) == 0;
        });
    if (inside) {
        return true;
    }
    return std::any_of(moduleFolders.begin(), moduleFolders.end(),
        [&folder](const std::wstring& moduleFolder) { return isSameFolder(folder, moduleFolder); });
}
//=============================================================================
static bool
isSameFolder(const std::wstring& folder1, const std::wstring& folder2)
{
    if (folder1 == folder2) {
        return true;
    }
    if (folder1.empty() || folder2.empty()) {
        return false;
    }
    std::error_code errorCode;
    const bool same = std::filesystem::equivalent(
        std::filesystem::path(FileSystemWrapper::Path(folder1).native()),
        std::filesystem::path(FileSystemWrapper::Path(folder2).native()), errorCode);
    return !errorCode && same;
}
//=============================================================================
static wstringVector
searchPathWithoutUserPath()
{
    auto* manager = PathFunctionIndexerManager::getInstance();
    wstringVector folders = manager->getPathNameVector();
    // userpath is always listed first and has its own preference file.
    if (!folders.empty() && !manager->getUserPath().empty()) {
        folders.erase(folders.begin());
    }
    folders.erase(std::remove(folders.begin(), folders.end(), std::wstring()), folders.end());
    return folders;
}
//=============================================================================
static bool
writeTextFile(const std::filesystem::path& filename, const std::string& text)
{
    std::ofstream file(filename, std::ios::binary | std::ios::trunc);
    if (!file.is_open()) {
        return false;
    }
    file << text;
    file.close();
    return !file.fail();
}
//=============================================================================
static std::string
functionNameFromFilename(const std::wstring& filename)
{
    const std::string name = wstring_to_utf8(FileSystemWrapper::Path(filename).stem().wstring());
    auto isLetter = [](char c) { return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'); };
    const bool valid = !name.empty() && isLetter(name.front())
        && std::all_of(name.begin(), name.end(),
            [&](char c) { return isLetter(c) || (c >= '0' && c <= '9') || c == '_'; });
    return valid ? name : "pathdef";
}
//=============================================================================
static std::string
toCellLiteral(const wstringVector& folders)
{
    if (folders.empty()) {
        return "{}";
    }
    std::string text = "{ ...\n";
    for (const auto& folder : folders) {
        text += "    '";
        for (const char c : wstring_to_utf8(folder)) {
            text += c == '\'' ? std::string("''") : std::string(1, c);
        }
        text += "', ...\n";
    }
    return text + "  }";
}
//=============================================================================
static std::vector<std::string>
toUtf8(const wstringVector& folders)
{
    std::vector<std::string> result;
    result.reserve(folders.size());
    for (const auto& folder : folders) {
        result.push_back(wstring_to_utf8(folder));
    }
    return result;
}
//=============================================================================
static wstringVector
toWide(const nlohmann::json& folders)
{
    wstringVector result;
    for (const auto& folder : folders.get<std::vector<std::string>>()) {
        result.push_back(utf8_to_wstring(folder));
    }
    return result;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
