%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = closeLoopData(left, right, sgn, Ts)
  sys = left;
  sys = lti.clearDescription(sys);
  sys.TsValue = Ts;
  for k = 1:numel(left.FrequencyValue)
    a = left.ResponseValue(:, :, k);
    sys.ResponseValue(:, :, k) = (eye(size(a, 1)) - sgn * a * right.ResponseValue(:, :, k)) \ a;
  end
end
%=============================================================================
