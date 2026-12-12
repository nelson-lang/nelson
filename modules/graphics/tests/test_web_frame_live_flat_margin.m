%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A frame streamed to a live page keeps the data of a flat axes past its limits, so a
% pan drawn by the page shows it at once; other frames stop the data at the axes box.
function right = farthestPoint(bytes)
  headerLength = double(typecast(bytes(5:8), 'uint32'));
  frame = jsondecode(char(bytes(9:8 + headerLength)));
  right = -Inf;
  for k = 1:numel(frame.primitives)
    p = frame.primitives(k);
    if iscell(p), p = p{1}; end
    if ~strcmp(p.kind, 'polyline') || ~isfield(p, 'pointsBin') || ~strcmp(p.stroke, 'rgba(255,0,0,1.000000)')
      continue;
    end
    first = 8 + headerLength + p.pointsBin(1) + 1;
    xy = reshape(double(typecast(bytes(first:first + p.pointsBin(2) - 1), 'single')), 2, []);
    right = max(right, max(xy(1, :)));
  end
end
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [50 50 300 200]);
plot(ax, 0:10, 0:10, 'r');
xlim(ax, [0 5]);
boxRight = 50 + 300;
still = farthestPoint(nelson.graphics.internal.webFigureFrame(f));
live = farthestPoint(nelson.graphics.internal.webFigureFrame(f, true));
assert_istrue(still <= boxRight + 1);
assert_istrue(live > boxRight + 100);
close(f);
%=============================================================================
