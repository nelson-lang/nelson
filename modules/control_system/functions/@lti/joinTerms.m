%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function terms = joinTerms(left, right, operation, rules)
  % left and right hold one term per output and input
  % rules: add, multiply and isZero functions, and the zero term
  switch operation
    case 'horizontal'
      terms = [left, right];
    case 'vertical'
      terms = [left; right];
    case 'append'
      terms = repmat({rules.zero}, size(left) + size(right));
      terms(1:size(left, 1), 1:size(left, 2)) = left;
      terms(size(left, 1) + 1:end, size(left, 2) + 1:end) = right;
    case 'sum'
      terms = left;
      for k = 1:numel(left)
        terms{k} = addTerms(left{k}, right{k}, rules);
      end
    case 'elementwise'
      terms = left;
      for k = 1:numel(left)
        terms{k} = multiplyTerms(left{k}, right{k}, rules);
      end
    otherwise
      terms = cell(size(left, 1), size(right, 2));
      for i = 1:size(left, 1)
        for j = 1:size(right, 2)
          term = rules.zero;
          for k = 1:size(left, 2)
            term = addTerms(term, multiplyTerms(left{i, k}, right{k, j}, rules), rules);
          end
          terms{i, j} = term;
        end
      end
  end
end
%=============================================================================
function term = addTerms(left, right, rules)
  if rules.isZero(left)
    term = right;
  elseif rules.isZero(right)
    term = left;
  else
    term = rules.add(left, right);
  end
end
%=============================================================================
function term = multiplyTerms(left, right, rules)
  if rules.isZero(left) || rules.isZero(right)
    term = rules.zero;
  else
    term = rules.multiply(left, right);
  end
end
%=============================================================================
