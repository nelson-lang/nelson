%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [x, y, h, s] = treelayout(parent, post)
  % [x, y, h, s] = treelayout(parent, post): coordinates in the unit square
  % of the nodes of the tree (or forest) given by its parent vector (0 for a
  % root), the tree height h and the number of vertices s in the top-level
  % separator (from the root down to the first node that does not have
  % exactly one child; 0 for a forest of several trees).
  narginchk(1, 2);
  if nargin < 2
    post = [];
  end
  if ~(isnumeric(parent) && isreal(parent)) || ~(isvector(parent) || isempty(parent))
    error('Nelson:graph_algorithms:invalidParent', _('parent must be a real numeric vector of nonnegative integers.'));
  end
  [x, y, h, s] = nelson.graph_algorithms.internal.sparse_pattern('treelayout', double(parent(:)), double(post(:)));
end
%=============================================================================
