//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cstring>
#include "mex.h"
#include "MxAsserts.h"
#include "i18n.hpp"
#include "ErrorID.hpp"
#include "SprintF.hpp"
//=============================================================================
void
mexPrintAssertion(const char* test, const char* fname, int linenum, const char* message)
{
    std::string text;
    if (test != nullptr && strlen(test) > 0) {
        if ((message != nullptr) && (message[0] != 0)) {
            text = fmt::sprintf(Nelson::resolveMessageTemplate("Nelson:mex:assertionFailedAtLine2",
                                    "Assertion failed: %s, at line %d of file \"%s\".\n%s\n"),
                test, linenum, fname != nullptr ? fname : "", message);
        } else {
            text = fmt::sprintf(Nelson::resolveMessageTemplate("Nelson:mex:assertionFailedAtLine",
                                    "Assertion failed: %s, at line %d of file \"%s\".\n"),
                test, linenum, fname != nullptr ? fname : "");
        }
    } else {
        if ((message != nullptr) && (message[0] != 0)) {
            text = fmt::sprintf(Nelson::resolveMessageTemplate("Nelson:mex:assertionFailedAtLine4",
                                    "Assertion failed: at line %d of file \"%s\".\n%s\n"),
                linenum, fname != nullptr ? fname : "", message);
        } else {
            text = fmt::sprintf(Nelson::resolveMessageTemplate("Nelson:mex:assertionFailedAtLine3",
                                    "Assertion failed: at line %d of file \"%s\".\n"),
                linenum, fname != nullptr ? fname : "");
        }
    }
    mexErrMsgIdAndTxt("Nelson:MEX", "%s", text.c_str());
}
//=============================================================================
