%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Previous step of the 1, 2, 5 times a power of ten sequence.
function previous = polarPreviousNiceStep(step)
  [mantissa, scale] = polarNiceStepParts(step);
  switch mantissa
    case 1
      previous = 0.5 * scale;
    case 2
      previous = scale;
    otherwise
      previous = 2 * scale;
  end
end
%=============================================================================
