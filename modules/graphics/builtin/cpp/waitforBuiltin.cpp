//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <ctime>
#include <thread>
#include <chrono>
#include "waitforBuiltin.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOFiguresManager.hpp"
#include "GraphicsObject.hpp"
#include "GOHelpers.hpp"
#include "GORoot.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "GraphicsEnvironment.hpp"
#include "QueueProcessing.hpp"
#include "WebDesktopBridge.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static GraphicsObject*
getGraphicsObjectFromGraphicHandle(nelson_handle go)
{
    GraphicsObject* fp = nullptr;
    if (go == HANDLE_ROOT_OBJECT) {
        fp = getGraphicsRootObject();
    } else if (go >= HANDLE_OFFSET_OBJECT) {
        fp = findGraphicsObject(go, false);
    } else {
        fp = static_cast<GraphicsObject*>(findGOFigure(go));
    }
    return fp;
}
//=============================================================================
static void
processWaitEvents(Evaluator* eval)
{
#ifdef __EMSCRIPTEN__
    WebDesktopBridge::getInstance()->pumpWebEvents();
#endif
    GraphicsEnvironment::processGuiEvents();
    processPendingCallbacksAndTimers(eval);
    std::this_thread::sleep_for(std::chrono::milliseconds(1));
}
//=============================================================================
ArrayOfVector
GraphicsGateway::waitforBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargincheck(argIn, 1, 3);
    nargoutcheck(nLhs, 0, 0);

    if (!argIn[0].isGraphicsObject()) {
        Error(L"Nelson:graphics:expectedGraphicsObject:expectedGraphicsObjectS",
            L"Expected graphics object(s).");
    }
    nelson_handle go = argIn[0].asGraphicsObjectScalar();
    GraphicsObject* fp = getGraphicsObjectFromGraphicHandle(go);
    if (!fp) {
        Error(L"Nelson:graphics:invalidHandle", L"Invalid handle.");
    }
    const auto interrupted = [eval]() {
        return NelsonConfiguration::getInstance()->getInterruptPending(eval->getID());
    };

    if (argIn.size() == 1) {
        do {
            processWaitEvents(eval);
            fp = getGraphicsObjectFromGraphicHandle(go);
        } while (fp != nullptr && !interrupted());
        return retval;
    }

    GOGenericProperty* property = fp->findProperty(argIn[1].asWideString(), false);
    if (property == nullptr) {
        Error(L"Nelson:waitfor:BadProperty", L"Invalid property.");
    }
    const bool waitForValue = argIn.size() == 3;
    const ArrayOf comparisonValue = waitForValue ? argIn[2] : property->get();
    FunctionDef* isequaln = nullptr;
    if (!eval->getContext()->lookupFunction("isequaln", isequaln)) {
        Error(L"Nelson:waitfor:isequalnNotFound", L"isequaln not found.");
    }
    while (fp != nullptr && !interrupted()) {
        // A repaint can clear the modification flag before the wait sees it.
        ArrayOfVector inputs(2);
        inputs << property->get() << comparisonValue;
        const auto result = isequaln->evaluateFunction(eval, inputs, 1);
        if (result.size() != 1) {
            Error(L"Nelson:waitfor:isequalnLhsError", L"isequaln lhs error.");
        }
        if (result[0].asLogicalScalar() == waitForValue) {
            break;
        }
        processWaitEvents(eval);
        fp = getGraphicsObjectFromGraphicHandle(go);
    }
    return retval;
}
//=============================================================================
