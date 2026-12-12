//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "datatipBuiltin.hpp"
#include "GOConstructorHelpers.hpp"
#include "GODataTip.hpp"
#include "GOHelpers.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
ArrayOfVector
datatipBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;
    // nelson.graphics.internal.datatip(tip) makes an existing tip the current one
    if (argIn.size() == 1 && argIn[0].isGraphicsObject()) {
        go_handle current = argIn[0].asGraphicsObjectScalar();
        if (dynamic_cast<GODataTip*>(findGraphicsObject(current, false)) != nullptr) {
            GODataTip::setCurrent(current);
        }
        retval << argIn[0];
        return retval;
    }
    go_handle handle = GOCommonConstructorHelper(new GODataTip, argIn);
    // the tip created last is the one drawn highlighted
    GODataTip::setCurrent(handle);
    retval << graphicsObjectHandle(handle);
    return retval;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
