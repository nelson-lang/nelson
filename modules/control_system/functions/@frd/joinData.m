%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = joinData(left, right, operation, Ts)
  a = left.ResponseValue;
  b = right.ResponseValue;
  switch operation
    case 'sum'
      response = a + b;
    case 'elementwise'
      response = a .* b;
    case 'horizontal'
      response = cat(2, a, b);
    case 'vertical'
      response = cat(1, a, b);
    case 'append'
      count = size(a, 3);
      response = [a, zeros(size(a, 1), size(b, 2), count); zeros(size(b, 1), size(a, 2), count), b];
    otherwise
      response = zeros(size(a, 1), size(b, 2), size(a, 3));
      for k = 1:size(a, 3)
        response(:, :, k) = a(:, :, k) * b(:, :, k);
      end
  end
  sys = frd();
  sys.ResponseValue = response;
  sys.FrequencyValue = left.FrequencyValue;
  sys.FrequencyUnitValue = left.FrequencyUnitValue;
  sys.TsValue = Ts;
end
%=============================================================================
