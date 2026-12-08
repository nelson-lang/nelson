%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Most radial tick intervals a step may give: four for a mantissa of 5, five
% otherwise.
function n = polarMaxRadialIntervals(step)
  n = 5;
  if polarNiceStepParts(step) == 5
    n = 4;
  end
end
%=============================================================================
