%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws a parallel coordinates chart again after one of its properties is
% dot-set. The C++ set builtin calls this with the chart; after a resize of its
% figure, layoutOnly is true and only what the new size changes is drawn again.
function parallelplotRefresh(h, layoutOnly)
  if numel(h) ~= 1 || ~isgraphics(h, 'parallelplot')
    return
  end
  if nargin < 2
    layoutOnly = false;
  end
  parallelplotDraw(h, [], [], layoutOnly);
end
%=============================================================================
