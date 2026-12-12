%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [M, uR, uC] = matchpairs(Cost, costUnmatched, goal)
  % M = matchpairs(Cost, costUnmatched) matches rows to columns of Cost so
  % that the sum of the matched costs plus costUnmatched for each unmatched
  % row and column is minimal; goal 'max' maximizes it instead.
  narginchk(2, 3);
  if nargin < 3
    goal = 'min';
  end
  if ~(isnumeric(Cost) && isreal(Cost)) || ndims(Cost) > 2
    error('Nelson:graph_algorithms:invalidCost', _('Cost must be a real numeric matrix.'));
  end
  if ~(isnumeric(costUnmatched) && isreal(costUnmatched) && isscalar(costUnmatched)) || ~isfinite(costUnmatched)
    error('Nelson:graph_algorithms:invalidCostUnmatched', _('costUnmatched must be a finite real scalar.'));
  end
  goal = nelson.graph_algorithms.internal.optionChoice(goal, 'goal', {'min', 'max'});
  maximize = strcmp(goal, 'max');
  C = double(full(Cost));
  if (~maximize && any(C(:) == -Inf)) || (maximize && any(C(:) == Inf))
    error('Nelson:graph_algorithms:invalidCost', _('Cost must not contain -Inf (Inf when maximizing).'));
  end
  [m, n] = size(C);
  M = nelson.graph_algorithms.internal.sparse_pattern('matchpairs', C, double(costUnmatched), maximize);
  if isempty(M)
    M = zeros(0, 2);
  end
  uR = setdiff((1:m).', M(:, 1));
  uC = setdiff((1:n).', M(:, 2));
  uR = reshape(uR, [], 1);
  uC = reshape(uC, [], 1);
end
%=============================================================================
