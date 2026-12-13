%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function treeplot(parent, nodeSpec, edgeSpec)
  % treeplot(parent, nodeSpec, edgeSpec) plots the tree given by its parent
  % vector (0 for a root). nodeSpec and edgeSpec are line specifications
  % for the nodes (default 'ro') and the edges (default 'r'); '' hides them.
  narginchk(1, 3);
  if nargin < 2
    nodeSpec = 'ro';
  end
  if nargin < 3
    edgeSpec = 'r';
  end
  [x, y, h] = treelayout(parent);
  parent = double(parent(:)).';
  child = find(parent > 0);
  X = [x(child); x(parent(child)); NaN(1, numel(child))];
  Y = [y(child); y(parent(child)); NaN(1, numel(child))];
  ax = newplot();
  wasHold = ishold(ax);
  % nodes first: the edges line is the first child of the axes
  if ~isempty(nodeSpec)
    plot(ax, x, y, nodeSpec);
    hold(ax, 'on');
  end
  if ~isempty(edgeSpec)
    plot(ax, X(:), Y(:), edgeSpec);
  end
  if ~wasHold
    hold(ax, 'off');
  end
  xlabel(ax, sprintf(_('height = %d'), h));
  axis(ax, [0 1 0 1]);
end
%=============================================================================
