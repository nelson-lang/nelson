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
  rules.zero = {zeros(0, 1), zeros(0, 1), 0};
  rules.isZero = @(term) term{3} == 0;
  rules.multiply = @(x, y) {[x{1}; y{1}], [x{2}; y{2}], x{3} * y{3}};
  rules.add = @addFactored;
end
%=============================================================================
function term = addFactored(x, y)
  left = x{3} * realPoly([x{1}; y{2}]);
  right = y{3} * realPoly([y{1}; x{2}]);
  len = max(numel(left), numel(right));
  numerator = [zeros(1, len - numel(left)), left] + [zeros(1, len - numel(right)), right];
  scale = max(abs([left, right]));
  first = find(abs(numerator) > 1e-14 * scale, 1);
  if isempty(first)
    term = {zeros(0, 1), zeros(0, 1), 0};
  else
    numerator = numerator(first:end);
    term = {reshape(roots(numerator), [], 1), [x{2}; y{2}], numerator(1)};
  end
end
%=============================================================================
function p = realPoly(r)
  p = poly(reshape(r, 1, []));
  if norm(imag(p)) <= 1e-12 * norm(p)
    p = real(p);
  end
end
%=============================================================================
