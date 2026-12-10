//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "CallbackBase.hpp"
#include "AnonymousMacroFunctionDef.hpp"
#include "RuntimeDispatch.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "characters_encoding.hpp"
#include <memory>
//=============================================================================
namespace Nelson {
//=============================================================================
bool
CallbackBase::executeCallbackImpl(Evaluator* eval)
{
    // A drain run on the GUI thread for a waiting evaluator hands the callback back to it.
    bool result = false;
    callEvaluatorSync([&]() { result = executeCallbackInPlace(eval); });
    return result;
}
//=============================================================================
bool
CallbackBase::executeCallbackInPlace(Evaluator* eval)
{
    running = true;

    if (this->callbackAsArrayOf.isEmpty()) {
        running = false;
        return false;
    }

    if (callbackAsArrayOf.isCell()) {
        size_t nbElements = callbackAsArrayOf.elementCount();
        const ArrayOf* elements = (const ArrayOf*)callbackAsArrayOf.dataPointer();
        const ArrayOf& fhArrayOf = elements[0];
        // {function handle, args...} or {'function name', args...}
        const bool byName = fhArrayOf.isRowVectorCharacterArray();
        if (!fhArrayOf.isFunctionHandle() && !byName) {
            running = false;
            return false;
        }
        ArrayOfVector argIn;
        for (size_t k = 1; k < nbElements; ++k) {
            argIn.push_back(elements[k]);
        }
        try {
            if (byName) {
                const std::string name = wstring_to_utf8(fhArrayOf.asWideString());
                FunctionDefPtr funcDef = nullptr;
                if (!eval->lookupFunction(name, funcDef) || funcDef == nullptr) {
                    Error(L"Nelson:UndefinedFunction", L"Undefined function '%s'",
                        fhArrayOf.asWideString());
                }
                funcDef->evaluateFunction(eval, argIn, 0);
            } else {
                function_handle fh = fhArrayOf.asFunctionHandle();
                AnonymousMacroFunctionDef* anonymousFunction
                    = reinterpret_cast<AnonymousMacroFunctionDef*>(fh.anonymousHandle);
                anonymousFunction->evaluateFunction(eval, argIn, 0);
            }
        } catch (const NelsonException& e) {
            eval->getInterface()->errorMessage(e.formattedErrorMessage());
            eval->setLastErrorException(e);
            running = false;
            return false;
        }
        running = false;
        return true;
    } else if (callbackAsArrayOf.isRowVectorCharacterArray()
        || callbackAsArrayOf.isScalarStringArray()) {
        std::unique_ptr<wchar_t[]> buffer(callbackAsArrayOf.toAllocatedWideCString());
        std::wstring callbackString = buffer.get();
        callbackString += L"\n";
        try {
            bool result = eval->evaluateString(callbackString, true);
            running = false;
            return result;
        } catch (const NelsonException& e) {
            eval->getInterface()->errorMessage(e.formattedErrorMessage());
            eval->setLastErrorException(e);
            running = false;
            return false;
        }
    }
    running = false;
    return false;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
