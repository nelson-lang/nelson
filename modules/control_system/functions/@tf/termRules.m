%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function rules = termRules()
  rules.zero = {0, 1};
  rules.isZero = @(term) all(term{1} == 0);
  rules.multiply = @(x, y) {conv(x{1}, y{1}), conv(x{2}, y{2})};
  rules.add = @addFractions;
end
%=============================================================================
function term = addFractions(x, y)
  left = conv(x{1}, y{2});
  right = conv(y{1}, x{2});
  len = max(numel(left), numel(right));
  numerator = [zeros(1, len - numel(left)), left] + [zeros(1, len - numel(right)), right];
  if all(numerator == 0)
    term = {0, 1};
  else
    term = {numerator, conv(x{2}, y{2})};
  end
end
%=============================================================================
