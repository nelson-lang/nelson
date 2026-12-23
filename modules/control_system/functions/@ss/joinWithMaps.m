%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = joinWithMaps(left, right, inputMap, feedbackMap, outputMap, Ts)
  % left and right side by side, connected as in interconnect
  [A1, B1, C1, D1, E1, delays1] = fullMatrices(left);
  [A2, B2, C2, D2, E2, delays2] = fullMatrices(right);
  n1 = size(A1, 1);
  n2 = size(A2, 1);
  A = blkdiag(A1, A2);
  B = blkdiag(B1, B2);
  C = blkdiag(C1, C2);
  D = blkdiag(D1, D2);
  E = [];
  if ~isempty(E1) || ~isempty(E2)
    if isempty(E1)
      E1 = eye(n1);
    elseif isempty(E2)
      E2 = eye(n2);
    end
    E = blkdiag(E1, E2);
  end
  delays = [delays1; delays2];
  if ~isempty(delays)
    % the channels of the internal delays go after the others
    [outputs1, inputs1] = size(left);
    [outputs2, inputs2] = size(right);
    count1 = numel(delays1);
    count = numel(delays);
    rows = [1:outputs1, outputs1 + count1 + (1:outputs2)];
    rows = [rows, setdiff(1:size(D, 1), rows)];
    columns = [1:inputs1, inputs1 + count1 + (1:inputs2)];
    columns = [columns, setdiff(1:size(D, 2), columns)];
    B = B(:, columns);
    C = C(rows, :);
    D = D(rows, columns);
    inputMap = blkdiag(inputMap, eye(count));
    feedbackMap = blkdiag(feedbackMap, zeros(count));
    outputMap = blkdiag(outputMap, eye(count));
  end
  [A, B, C, D, E] = ss.interconnect(A, B, C, D, E, inputMap, feedbackMap, outputMap);
  sys = ss();
  sys.TsValue = Ts;
  sys = withMatrices(sys, A, B, C, D, E, delays);
  if size(A, 1) == n1 + n2
    sys = joinStates(sys, left, right);
  end
end
%=============================================================================
