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
% On a reversed axis the coordinates sent for a surface depend on the axis limits: after
% the limits change (a pan does that), the surface is drawn as a fresh one with the same
% limits.
function picture = drawnFrame(f)
  drawnow();
  fr = getframe(f);
  picture = double(fr.cdata);
end
%=============================================================================
fa = figure('Position', [100 100 400 300]);
surf(peaks(20));
set(gca, 'XDir', 'reverse');
limits = get(gca, 'XLim');
before = jsondecode(nelson.graphics.internal.webDisplayList(fa));
drawnFrame(fa);
set(gca, 'XLim', limits + 4);
after = jsondecode(nelson.graphics.internal.webDisplayList(fa));
moved = drawnFrame(fa);
fb = figure('Position', [100 100 400 300]);
surf(peaks(20));
set(gca, 'XDir', 'reverse');
set(gca, 'XLim', limits + 4);
fresh = drawnFrame(fb);
assert_istrue(~strcmp(before.surfaceGrids(1).x.revision, after.surfaceGrids(1).x.revision));
differing = nnz(any(abs(moved - fresh) > 24, 3));
assert_istrue(differing < 0.005 * size(moved, 1) * size(moved, 2));
close(fa);
close(fb);
%=============================================================================
