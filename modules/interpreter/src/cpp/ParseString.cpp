//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ParseString.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "Evaluator.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "ParserInterface.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
ArrayOfVector
Nelson::parseStringInput(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargoutcheck(nLhs, 0, 1);
    nargincheck(argIn, 1, 1);
    std::string command;
    if (argIn[0].isRowVectorCharacterArray() || argIn[0].isScalarStringArray()) {
        command = argIn[0].asUtf8String();
    } else {
        Error(L"Nelson:invalidType", L"Wrong type for argument #%d: %s expected.", (1), L"string");
    }
    ParserSessionResult parseSession;
    ParserState parserState = ParseError;
    NelsonException previousException(eval->getLastErrorException());
    try {
        parseSession = parseStringSession(eval->lexerContext, command + "\n");
        parserState = parseSession.parserContext.state();
        if (parserState == ParseError) {
            eval->setLastErrorException(previousException);
        }
    } catch (const NelsonException&) {
        parserState = ParseError;
        eval->setLastErrorException(previousException);
    }
    switch (parserState) {
    case ScriptBlock: {
        retval << ArrayOf::characterArray("script");
    } break;
    case FuncDef: {
        if (parseSession.parserContext.macroFunctionDef != nullptr) {
            retval << ArrayOf::characterArray("function");
        } else {
            retval << ArrayOf::characterArray("script");
        }
    } break;
    case ClassDef: {
        retval << ArrayOf::characterArray("classdef");
    } break;
    default: {
        retval << ArrayOf::characterArray("error");
    } break;
    }
    return retval;
}
//=============================================================================
