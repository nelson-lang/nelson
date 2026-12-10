//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include "Evaluator.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// One turn of a wait on the figures (waitfor, waitforbuttonpress): the window and page
// events, the callbacks and timers due and the tasks the page sends, then a short sleep.
void
processGraphicsWaitEvents(Evaluator* eval);
//=============================================================================
// Whether Ctrl+C asked the evaluator to stop.
bool
graphicsWaitInterrupted(Evaluator* eval);
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
