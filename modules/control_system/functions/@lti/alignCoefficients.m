%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [numerator, denominator] = alignCoefficients(numerator, denominator, variable)
  % zeros give the same length to the coefficients of each channel: before them,
  % or after them when the variable is z^-1 or q^-1 (coefficients in ascending order)
  if ~isequal(size(numerator), size(denominator))
    return
  end
  isAscending = endsWith(variable, '^-1');
  for k = 1:numel(numerator)
    if isempty(numerator{k}) || isempty(denominator{k})
      error('Nelson:control_system:invalidType', '%s expected.', 'Non-empty coefficients');
    end
    num = removeUnusedZeros(numerator{k}, isAscending);
    den = removeUnusedZeros(denominator{k}, isAscending);
    len = max(numel(num), numel(den));
    if isAscending
      numerator{k} = [num, zeros(1, len - numel(num))];
      denominator{k} = [den, zeros(1, len - numel(den))];
    else
      numerator{k} = [zeros(1, len - numel(num)), num];
      denominator{k} = [zeros(1, len - numel(den)), den];
    end
  end
end
%=============================================================================
function x = removeUnusedZeros(x, isAscending)
  x = reshape(double(x), 1, []);
  if isAscending
    x = x(1:max([1, find(x ~= 0, 1, 'last')]));
  else
    x = x(min([numel(x), find(x ~= 0, 1)]):end);
  end
end
%=============================================================================
