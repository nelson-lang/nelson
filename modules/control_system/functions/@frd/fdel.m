%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = fdel(sys, w)
  % removes the frequencies that are the closest to the given ones
  narginchk(2, 2);
  nargoutchk(0, 1);
  frequency = sys.Frequency;
  isKept = true(size(frequency));
  for k = 1:numel(w)
    [~, closest] = min(abs(frequency - w(k)));
    isKept(closest) = false;
  end
  sys = selectPoints(sys, isKept);
end
%=============================================================================
