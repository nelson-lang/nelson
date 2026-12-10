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
% brushing 1e6 points: a new BrushData, then a frame
f = figure('Position', [100 100 640 480]);
x = linspace(0, 100, 1e6);
l = plot(x, sin(x));
drawnow();
tic()
for k = 1:10
  b = false(1, numel(x));
  b(k * 1000:k * 1000 + 200000) = true;
  l.BrushData = uint8(b);
  drawnow();
end
toc()
close(f);
%=============================================================================
