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
#include "Context.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "RecursionStack.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    // Scopes popped on this thread, reused by the next pushes: a new scope allocates each
    // of its tables, which costs more than the call of a small function.
    class ScopePool
    {
    public:
        ScopePool() = default;
        ScopePool(const ScopePool&) = delete;
        ScopePool&
        operator=(const ScopePool&)
            = delete;
        ~ScopePool()
        {
            for (Scope* scope : scopes) {
                delete scope;
            }
        }
        Scope*
        take()
        {
            if (scopes.empty()) {
                return nullptr;
            }
            Scope* scope = scopes.back();
            scopes.pop_back();
            return scope;
        }
        // the scope is cleared before it is pooled: a value it releases may run code that
        // pushes scopes, and that code must not be given this one
        void
        give(Scope* scope)
        {
            bool reusable = false;
            try {
                reusable = scopes.size() < maximumPooledScopes && scope->clearForReuse();
                if (reusable) {
                    scopes.push_back(scope);
                }
            } catch (...) {
                reusable = false;
            }
            if (!reusable) {
                delete scope;
            }
        }

    private:
        static constexpr size_t maximumPooledScopes = 32;
        std::vector<Scope*> scopes;
    };
    //=============================================================================
    thread_local ScopePool scopePool;
    //=============================================================================
} // namespace
//=============================================================================
void
Context::pushScope(const std::string& name)
{
    Scope* sc = nullptr;
    if (scopestack.size() > getRecursionDepth()) {
        Error(L"Nelson:stackDepthExceeded", L"Allowable stack depth exceeded...");
    }
    try {
        sc = scopePool.take();
        if (sc == nullptr) {
            sc = new Scope(name);
        } else {
            sc->reuseAs(name, std::wstring());
        }
        scopestack.emplace_back(sc);
    } catch (const std::bad_alloc&) {
        delete sc;
        Error(L"Nelson:stackDepthExceeded", L"Allowable stack depth exceeded...");
    }
}
//=============================================================================
void
Context::pushScope(const std::string& name, const std::wstring& fullfilename)
{
    Scope* sc = nullptr;
    if (scopestack.size() > getRecursionDepth()) {
        Error(L"Nelson:stackDepthExceeded", L"Allowable stack depth exceeded...");
    }
    // a recursive call starts from a copy of its caller's scope
    Scope* origin = (!scopestack.empty() && scopestack.back()->isScopeOf(name, fullfilename))
        ? scopestack.back()
        : nullptr;
    try {
        sc = scopePool.take();
        if (sc == nullptr) {
            sc = origin != nullptr ? new Scope(*origin) : new Scope(name, fullfilename);
        } else if (origin != nullptr) {
            sc->reuseAs(*origin);
        } else {
            sc->reuseAs(name, fullfilename);
        }
        scopestack.emplace_back(sc);
    } catch (const std::bad_alloc&) {
        delete sc;
        Error(L"Nelson:stackDepthExceeded", L"Allowable stack depth exceeded...");
    }
}
//=============================================================================
void
Context::popScope()
{
    if (scopestack.size() == 1) {
        Error(L"Nelson:interpreter:cannotPopGlobalScope",
            L"Attempt to pop global scope off of context stack!");
    }
    Scope* sc = scopestack.back();
    scopestack.pop_back();
    scopePool.give(sc);
}
//=============================================================================
void
Context::bypassScope(int count)
{
    if (count < 0) {
        count = (int)(scopestack.size() - 2);
    }
    if (count >= (int)scopestack.size()) {
        return;
    }
    for (int i = 0; i < count; i++) {
        bypassstack.push_back(scopestack.back());
        scopestack.pop_back();
    }
}
//=============================================================================
void
Context::restoreBypassedScopes()
{
    std::reverse(bypassstack.begin(), bypassstack.end());
    for (auto* scope : bypassstack) {
        scopestack.push_back(scope);
    }
    bypassstack.clear();
}
//=============================================================================
void
Context::restoreBypassedScopes(int count)
{
    if (count <= 0 || bypassstack.empty()) {
        return;
    }
    int toRestore = std::min(count, static_cast<int>(bypassstack.size()));
    for (int i = 0; i < toRestore; ++i) {
        scopestack.push_back(bypassstack.back());
        bypassstack.pop_back();
    }
}
//=============================================================================
Scope*
Context::getCallerScope()
{
    if (scopestack.size() < 2) {
        return scopestack.empty() ? nullptr : scopestack[0];
    }
    return scopestack[scopestack.size() - 2];
}
//=============================================================================
Scope*
Context::getBaseScope()
{
    return scopestack.size() > 1 ? scopestack[1] : nullptr;
}
//=============================================================================
stringVector
Context::getLockedVariables()
{
    return scopestack.back()->getLockedVariables();
}
//=============================================================================
bool
Context::isLockedVariable(const std::string& varname)
{
    return scopestack.back()->isLockedVariable(varname);
}
//=============================================================================
bool
Context::lockVariable(const std::string& varname)
{
    return scopestack.back()->lockVariable(varname);
}
//=============================================================================
bool
Context::unlockVariable(const std::string& varname)
{
    return scopestack.back()->unlockVariable(varname);
}
//=============================================================================
size_t
Context::getRecursionDepth()
{
    return currentrecursiondepth;
}
//=============================================================================
bool
Context::setRecursionDepth(size_t newDepth)
{
    if (newDepth <= MAX_RECURSION_FUNCTION_CALL) {
        currentrecursiondepth = newDepth;
        return true;
    }
    return false;
}
//=============================================================================
size_t
Context::maximumRecursionDepth()
{
    return MAX_RECURSION_FUNCTION_CALL;
}
//=============================================================================
std::string
Context::getMangledPrivateFunction(const std::wstring& directory, const std::string& functionName)
{
    return wstring_to_utf8(directory) + "/private/" + functionName;
}
//=============================================================================
bool
Context::isInMacroFile()
{
    Scope* scope = getCurrentScope();
    if (scope) {
        return scope->isInMacroFile();
    }
    return false;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
