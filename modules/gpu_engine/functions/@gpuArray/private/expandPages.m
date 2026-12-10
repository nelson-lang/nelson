%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [X, Y, ok] = expandPages(X, Y)
  % repeats the pages of X or Y so that both have the same page dimensions
  sx = size(X);
  sy = size(Y);
  count = max(numel(sx), numel(sy));
  sx(end + 1:count) = 1;
  sy(end + 1:count) = 1;
  px = sx(3:end);
  py = sy(3:end);
  ok = all(px == py | px == 1 | py == 1);
  if ~ok || isequal(px, py) || prod(px) == 1 || prod(py) == 1
    return;
  end
  pages = max(px, py);
  X = repmat(X, [1 1 pages ./ px]);
  Y = repmat(Y, [1 1 pages ./ py]);
end
%=============================================================================
