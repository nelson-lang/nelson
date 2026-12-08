%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Next step of the 1, 2, 5 times a power of ten sequence.
function next = polarNextNiceStep(step)
  [mantissa, scale] = polarNiceStepParts(step);
  switch mantissa
    case 1
      next = 2 * scale;
    case 2
      next = 5 * scale;
    otherwise
      next = 10 * scale;
  end
end
%=============================================================================
