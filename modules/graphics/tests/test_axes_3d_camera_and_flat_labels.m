%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A 3D view keeps its camera however unequal the data ranges: the up vector stays z while the
% view, seen in the box the aspect ratio scales, is not along it. The tick labels of a flat
% ruler hang under their ticks, and the power of ten of the vertical ruler takes the room of
% its raised exponent. Insets measured against the reference, in pixels.
%=============================================================================
function inset = tight_inset_pixels(ax, figureSize)
  inset = ax.TightInset .* [figureSize figureSize];
end
%=============================================================================
for s = [1 100 1e6]
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes('Parent', f);
  surf(ax, peaks(10) * s);
  drawnow();
  asserts.isequal(ax.CameraUpVector, [0 0 1]);
  asserts.isapprox(ax.Position, [0.13 0.11 0.775 0.815], 1e-12);
  inset = tight_inset_pixels(ax, [560 420]);
  asserts.istrue(inset(3) > 20);
  asserts.isapprox(inset(4), 0, 0, 1e-6);
  close(f);
end
%=============================================================================
% {view, figure size, expected inset}
cases = { ...
  [45 10], [560 420], [24.05 16.9 27.05 0]; ...
  [-37.5 10], [800 400], [29.09 16.9 29 0]; ...
  [45 5], [560 420], [24.92 27.96 15 0]};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 cases{k, 2}]);
  ax = axes('Parent', f);
  surf(ax, peaks(10));
  view(ax, cases{k, 1});
  drawnow();
  asserts.isapprox(tight_inset_pixels(ax, cases{k, 2}), cases{k, 3}, 0, 1.5);
  close(f);
end
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes('Parent', f);
surf(ax, peaks(10) * 1e-4);
drawnow();
inset = tight_inset_pixels(ax, [560 420]);
asserts.isapprox(inset(1), 36.75, 0, 1);
close(f);
