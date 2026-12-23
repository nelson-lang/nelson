%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = closeLoopData(left, right, sgn, Ts)
  [outputs1, inputs1] = size(left);
  if isempty(right.A) && isempty(right.InternalDelayValue) && all(right.D(:) == 0)
    sys = left;
    sys.TsValue = Ts;
    return
  end
  inputMap = [eye(inputs1); zeros(outputs1, inputs1)];
  feedbackMap = [zeros(inputs1, outputs1), sgn * eye(inputs1); eye(outputs1), zeros(outputs1, inputs1)];
  outputMap = [eye(outputs1), zeros(outputs1, inputs1)];
  sys = joinWithMaps(left, right, inputMap, feedbackMap, outputMap, Ts);
end
%=============================================================================
