//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { scope } from './Scope.js';
import { xyScope } from './xyScope.js';
import { xyzScope } from './xyzScope.js';
import { gotoBlock } from './Goto.js';
import { display } from './Display.js';
//=============================================================================
export const blockDefinitions = {
  Scope: { render: scope },
  xyScope: { render: xyScope },
  xyzScope: { render: xyzScope },
  Goto: { render: gotoBlock },
  Display: { render: display },
};
//=============================================================================
