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
% the point nearest to a location among 1e6 points, as a data tip finds it
f = figure('Position', [100 100 640 480]);
x = linspace(0, 100, 1e6);
y = sin(x);
l = plot(x, y);
drawnow();
tic()
for k = 1:20
  d = datatip(l, x(k * 40000), y(k * 40000));
  delete(d);
end
toc()
close(f);
%=============================================================================
