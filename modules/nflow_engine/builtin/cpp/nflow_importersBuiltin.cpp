//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Registry of model importers: an importer turns a file of another format into
// a .nflow model. open_system, load_system, uiopen, the file associations and
// the editor's Import menu look the file extension up here. The handler is
// kept as a function name so that the registry holds no interpreter object.
//=============================================================================
#include "nflow_importersBuiltin.hpp"
#include "NFlowNelsonBridge.hpp"
#include "characters_encoding.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include <algorithm>
#include <cwctype>
#include <mutex>
#include <nlohmann/json.hpp>
#include <string>
#include <vector>
//=============================================================================
namespace Nelson::NFlowGateway {
//=============================================================================
namespace {
    //=============================================================================
    struct ImporterEntry
    {
        std::wstring extension;
        std::wstring handler;
        std::wstring description;
        std::wstring module;
    };
    //=============================================================================
    std::vector<ImporterEntry>&
    registry()
    {
        static std::vector<ImporterEntry> entries;
        return entries;
    }
    //=============================================================================
    std::mutex&
    registryMutex()
    {
        static std::mutex m;
        return m;
    }
    //=============================================================================
    bool
    isText(const ArrayOf& value)
    {
        return value.isRowVectorCharacterArray() || (value.isStringArray() && value.isScalar())
            || (value.isCharacterArray() && value.isEmpty());
    }
    //=============================================================================
    std::wstring
    textArgument(const ArrayOf& value, const wchar_t* what)
    {
        if (!isText(value)) {
            Error(L"Nelson:nflow_engine:importerArgument", L"%s must be a text.", what);
        }
        if (value.isEmpty()) {
            return std::wstring();
        }
        return value.asWideString();
    }
    //=============================================================================
    // '.SLX', 'slx' and '.slx' all give '.slx'.
    std::wstring
    normalizeExtension(const ArrayOf& value)
    {
        std::wstring ext = textArgument(value, L"The file extension");
        const auto first = ext.find_first_not_of(L" \t");
        const auto last = ext.find_last_not_of(L" \t");
        ext = (first == std::wstring::npos) ? std::wstring() : ext.substr(first, last - first + 1);
        if (!ext.empty() && ext[0] != L'.') {
            ext.insert(ext.begin(), L'.');
        }
        std::transform(ext.begin(), ext.end(), ext.begin(),
            [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
        bool valid = ext.size() > 1;
        for (size_t k = 1; valid && k < ext.size(); ++k) {
            const wchar_t c = ext[k];
            valid = std::iswalnum(c) != 0 || c == L'_' || c == L'-';
        }
        if (!valid) {
            Error(L"Nelson:nflow_engine:importerExtension",
                L"Invalid file extension: '%s'. An extension is a dot followed by letters, digits, "
                L"'_' or '-'.",
                ext.c_str());
        }
        if (ext == L".nflow") {
            Error(L"Nelson:nflow_engine:importerExtension:reserved",
                L"'.nflow' files are NFlow models: they need no importer.");
        }
        return ext;
    }
    //=============================================================================
    ArrayOf
    entriesToCell(const std::vector<ImporterEntry>& entries)
    {
        const indexType n = static_cast<indexType>(entries.size());
        Dimensions dims(n, 4);
        ArrayOf* elements = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, n * 4));
        for (indexType k = 0; k < n; ++k) {
            const ImporterEntry& e = entries[k];
            // Column-major: element (k, c) is at k + c * n.
            elements[k] = ArrayOf::characterArray(e.extension);
            elements[k + n] = ArrayOf::characterArray(e.handler);
            elements[k + 2 * n] = ArrayOf::characterArray(e.description);
            elements[k + 3 * n] = ArrayOf::characterArray(e.module);
        }
        return ArrayOf(NLS_CELL_ARRAY, dims, elements);
    }
    //=============================================================================
} // namespace
//=============================================================================
ArrayOfVector
nflow_registerImporterBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 4);
    nargoutcheck(nLhs, 0, 1);
    ImporterEntry entry;
    entry.extension = normalizeExtension(argIn[0]);
    entry.handler = textArgument(argIn[1], L"The importer function name");
    if (entry.handler.empty()) {
        Error(L"Nelson:nflow_engine:importerArgument:handlerEmpty",
            L"The importer function name is empty.");
    }
    if (argIn.size() > 2) {
        entry.description = textArgument(argIn[2], L"The importer description");
    }
    if (argIn.size() > 3) {
        entry.module = textArgument(argIn[3], L"The importer module");
    }
    {
        std::scoped_lock lock(registryMutex());
        auto& entries = registry();
        auto it = std::find_if(entries.begin(), entries.end(),
            [&](const ImporterEntry& e) { return e.extension == entry.extension; });
        // Registering an extension again replaces its importer (a module that
        // is reloaded registers itself again).
        if (it != entries.end()) {
            *it = entry;
        } else {
            entries.push_back(entry);
        }
    }
    ArrayOfVector retval;
    if (nLhs > 0) {
        retval << ArrayOf::characterArray(entry.extension);
    }
    return retval;
}
//=============================================================================
ArrayOfVector
nflow_unregisterImporterBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    const std::wstring ext = normalizeExtension(argIn[0]);
    bool removed = false;
    {
        std::scoped_lock lock(registryMutex());
        auto& entries = registry();
        const auto before = entries.size();
        entries.erase(std::remove_if(entries.begin(), entries.end(),
                          [&](const ImporterEntry& e) { return e.extension == ext; }),
            entries.end());
        removed = entries.size() != before;
    }
    ArrayOfVector retval;
    retval << ArrayOf::logicalScalar(removed);
    return retval;
}
//=============================================================================
ArrayOfVector
nflow_importersBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 1);
    nargoutcheck(nLhs, 0, 1);
    std::vector<ImporterEntry> selected;
    {
        std::scoped_lock lock(registryMutex());
        if (argIn.empty()) {
            selected = registry();
        } else {
            // A lookup never fails: an extension that cannot be registered
            // ('.nflow', none, invalid characters) simply has no importer.
            std::wstring ext = textArgument(argIn[0], L"The file extension");
            if (!ext.empty() && ext[0] != L'.') {
                ext.insert(ext.begin(), L'.');
            }
            std::transform(ext.begin(), ext.end(), ext.begin(),
                [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
            for (const auto& e : registry()) {
                if (e.extension == ext) {
                    selected.push_back(e);
                }
            }
        }
    }
    std::sort(selected.begin(), selected.end(),
        [](const ImporterEntry& a, const ImporterEntry& b) { return a.extension < b.extension; });
    ArrayOfVector retval;
    retval << entriesToCell(selected);
    return retval;
}
//=============================================================================
std::string
nflowImportersJson()
{
    std::vector<ImporterEntry> entries;
    {
        std::scoped_lock lock(registryMutex());
        entries = registry();
    }
    std::sort(entries.begin(), entries.end(),
        [](const ImporterEntry& a, const ImporterEntry& b) { return a.extension < b.extension; });
    nlohmann::json out = nlohmann::json::array();
    for (const auto& e : entries) {
        out.push_back({ { "extension", wstring_to_utf8(e.extension) },
            { "description", wstring_to_utf8(e.description) },
            { "module", wstring_to_utf8(e.module) } });
    }
    return out.dump();
}
//=============================================================================
} // namespace Nelson::NFlowGateway
//=============================================================================
