//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SimEngineStrings.hpp"
#include <cmath>
#include <mutex>
#include <unordered_map>
#include <vector>
//=============================================================================
namespace Nelson {
namespace NFlow {
    //=============================================================================
    namespace {
        struct StringTable
        {
            std::mutex mutex;
            std::unordered_map<std::string, size_t> ids;
            std::vector<std::string> texts { std::string() };
            int activeRuns = 0;

            void
            clearLocked()
            {
                ids.clear();
                texts.assign(1, std::string());
            }
        };

        StringTable&
        table()
        {
            static StringTable t;
            return t;
        }
    } // namespace
    //=============================================================================
    double
    internString(const std::string& text)
    {
        if (text.empty()) {
            return 0.0;
        }
        StringTable& t = table();
        std::lock_guard<std::mutex> lock(t.mutex);
        auto it = t.ids.find(text);
        if (it != t.ids.end()) {
            return static_cast<double>(it->second);
        }
        const size_t id = t.texts.size();
        t.texts.push_back(text);
        t.ids.emplace(text, id);
        return static_cast<double>(id);
    }
    //=============================================================================
    std::string
    stringOf(double id)
    {
        if (!std::isfinite(id) || id < 1.0) {
            return std::string();
        }
        StringTable& t = table();
        std::lock_guard<std::mutex> lock(t.mutex);
        const size_t k = static_cast<size_t>(std::llround(id));
        return k < t.texts.size() ? t.texts[k] : std::string();
    }
    //=============================================================================
    size_t
    stringTableSize()
    {
        StringTable& t = table();
        std::lock_guard<std::mutex> lock(t.mutex);
        return t.texts.size();
    }
    //=============================================================================
    StringTableScope::StringTableScope()
    {
        StringTable& t = table();
        std::lock_guard<std::mutex> lock(t.mutex);
        if (t.activeRuns == 0) {
            t.clearLocked();
        }
        ++t.activeRuns;
    }
    //=============================================================================
    StringTableScope::~StringTableScope()
    {
        StringTable& t = table();
        std::lock_guard<std::mutex> lock(t.mutex);
        if (t.activeRuns > 0) {
            --t.activeRuns;
        }
    }
    //=============================================================================
} // namespace NFlow
} // namespace Nelson
//=============================================================================
