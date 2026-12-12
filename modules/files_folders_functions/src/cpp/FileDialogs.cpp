//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <filesystem>
#include "FileDialogs.hpp"
#include "DialogDirectories.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "GuiDialogProvider.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static bool
isTextArgument(const ArrayOf& argument);
static std::wstring
textArgument(const ArrayOfVector& argIn, size_t index);
static std::wstring
fileFilter(const ArrayOfVector& argIn);
static ArrayOfVector
canceledFileSelection();
//=============================================================================
ArrayOfVector
UiGetFile(const ArrayOfVector& argIn, bool saveMode)
{
    const std::wstring filter = fileFilter(argIn);
    std::wstring title = textArgument(argIn, 1);
    if (title.empty()) {
        title = saveMode ? L"Save File" : L"Open File";
    }
    const std::wstring explicitPath = textArgument(argIn, 2);
    const std::wstring historyKey = saveMode ? L"desktop.save" : L"desktop.open";
    std::wstring explicitDirectory = explicitPath;
    std::wstring suggestedName;
    if (saveMode && !explicitPath.empty() && explicitPath != L".") {
        std::error_code ec;
        std::filesystem::path info(explicitPath);
        if (!std::filesystem::is_directory(info, ec)) {
            suggestedName = info.filename().wstring();
            std::wstring parent = info.parent_path().wstring();
            explicitDirectory = (parent == L".") ? std::wstring() : parent;
        }
    }
    std::error_code ec;
    const std::wstring currentPath = std::filesystem::current_path(ec).wstring();
    const std::wstring path = resolveDialogDirectory(historyKey, explicitDirectory, currentPath);

    if (hasGuiDialogProvider()) {
        GuiDialogRequest request;
        request.kind = L"file";
        request.title = title;
        request.fileMode = saveMode ? L"save" : L"open";
        request.defaultPath = path;
        request.suggestedName = suggestedName;
        request.historyKey = historyKey;
        request.fileFilters.push_back(filter);
        GuiDialogResponse response;
        if (runGuiDialog(request, response)) {
            if (!response.ok || response.path.empty()) {
                return canceledFileSelection();
            }
            std::filesystem::path picked(response.path);
            const std::wstring directory = picked.parent_path().wstring();
            setDialogDirectory(historyKey, directory);
            std::wstring directoryWithSeparator = directory;
            if (!directoryWithSeparator.empty() && directoryWithSeparator.back() != L'/'
                && directoryWithSeparator.back() != L'\\') {
                directoryWithSeparator += (wchar_t)std::filesystem::path::preferred_separator;
            }
            ArrayOfVector out;
            out << ArrayOf::characterArray(picked.filename().wstring());
            out << ArrayOf::characterArray(directoryWithSeparator);
            out << ArrayOf::doubleScalar(1);
            return out;
        }
    }
    Error(L"Nelson:uigetfile:noDisplay",
        L"File dialogs require a graphical desktop, which is not available.");
    return canceledFileSelection();
}
//=============================================================================
ArrayOf
UiGetDirectory(const ArrayOfVector& argIn)
{
    const std::wstring pathOrigin = textArgument(argIn, 0);
    const std::wstring title = textArgument(argIn, 1);
    const std::wstring historyKey = L"desktop.directory";
    std::error_code ec;
    const std::wstring currentPath = std::filesystem::current_path(ec).wstring();
    const std::wstring initialDirectory
        = resolveDialogDirectory(historyKey, pathOrigin, currentPath);
    if (hasGuiDialogProvider()) {
        GuiDialogRequest request;
        request.kind = L"file";
        request.title = title.empty() ? _W("Select a directory") : title;
        request.fileMode = L"dir";
        request.defaultPath = initialDirectory;
        request.historyKey = historyKey;
        GuiDialogResponse response;
        if (runGuiDialog(request, response) && response.ok && !response.path.empty()) {
            setDialogDirectory(historyKey, response.path);
            return ArrayOf::characterArray(response.path);
        }
    }
    // canceled, or no front end to ask
    return ArrayOf::doubleScalar(0);
}
//=============================================================================
bool
isTextArgument(const ArrayOf& argument)
{
    return argument.isRowVectorCharacterArray()
        || (argument.isCharacterArray() && argument.isEmpty())
        || (argument.isStringArray() && argument.isScalar());
}
//=============================================================================
// Text argument #index+1 (title, folder or file name); empty when absent.
std::wstring
textArgument(const ArrayOfVector& argIn, size_t index)
{
    if (argIn.size() <= index) {
        return {};
    }
    if (!isTextArgument(argIn[index])) {
        Error(L"Nelson:invalidType", L"Wrong type for argument #%d: %s expected.", (int)(index + 1),
            L"string");
    }
    return argIn[index].isEmpty() ? std::wstring() : argIn[index].asWideString();
}
//=============================================================================
// Builds a filter string ("Description (*.ext);;All Files (*)") from the first argument.
// The front ends parse it.
std::wstring
fileFilter(const ArrayOfVector& argIn)
{
    if (argIn.empty()) {
        return L"All Files (*)";
    }
    const ArrayOf& filter = argIn[0];
    if (filter.isCellArrayOfCharacterVectors()) {
        // column major storage, also for the Nx2 form
        wstringVector parts = filter.asWideStringVector(false);
        if (parts.empty()) {
            return L"All Files (*)";
        }
        Dimensions dims = filter.dimensions();
        const size_t rows = (size_t)dims.rows();
        const size_t columns = (size_t)dims.columns();
        wstringVector filters;
        if (parts.size() == rows * columns && columns == 2 && rows >= 1) {
            // Nx2 cell: { pattern, description ; ... } (column major storage)
            for (size_t row = 0; row < rows; ++row) {
                const std::wstring pattern = parts[row];
                const std::wstring description = parts[rows + row];
                if (description.empty()) {
                    filters.push_back(pattern);
                } else {
                    filters.push_back(description + L" (" + pattern + L")");
                }
            }
        } else {
            for (const std::wstring& part : parts) {
                filters.push_back(part);
            }
        }
        std::wstring joined;
        for (const std::wstring& f : filters) {
            if (f.empty()) {
                continue;
            }
            if (!joined.empty()) {
                joined += L";;";
            }
            joined += f;
        }
        return joined.empty() ? L"All Files (*)" : joined;
    }
    if (!isTextArgument(filter)) {
        Error(L"Nelson:invalidType", L"Wrong type for argument #%d: %s expected.", 1,
            L"string or cell");
    }
    const std::wstring text = filter.isEmpty() ? std::wstring() : filter.asWideString();
    return text.empty() ? L"All Files (*)" : text;
}
//=============================================================================
ArrayOfVector
canceledFileSelection()
{
    ArrayOfVector out;
    out << ArrayOf::doubleScalar(0);
    out << ArrayOf::doubleScalar(0);
    out << ArrayOf::doubleScalar(0);
    return out;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
