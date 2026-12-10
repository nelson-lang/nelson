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
close all;
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
camtarget(ax, [0 0 0]);
campos(ax, [0 0 30]);
camup(ax, [0 1 0]);
camdolly(ax, 0.2, 0.1, 0);
asserts.isapprox(campos(ax), [4 2 30], 1e-9);
asserts.isapprox(camtarget(ax), [4 2 0], 1e-9);
asserts.isapprox(camup(ax), [0 1 0], 1e-12);
asserts.isequal(ax.CameraUpVectorMode, 'manual');
%=============================================================================
campos(ax, [0 0 30]);
camtarget(ax, [0 0 0]);
camdolly(ax, 1, 2, 3, 'movetarget', 'data');
asserts.isapprox(campos(ax), [1 2 33], 1e-9);
asserts.isapprox(camtarget(ax), [1 2 3], 1e-9);
%=============================================================================
campos(ax, [0 0 30]);
camtarget(ax, [0 0 0]);
camdolly(ax, 0.1, 0.2, 0.5, 'fixtarget');
asserts.isapprox(campos(ax), [2 4 15], 1e-9);
asserts.isapprox(camtarget(ax), [0 0 0], 1e-12);
%=============================================================================
campos(ax, [0 0 30]);
camtarget(ax, [0 0 0]);
camdolly(ax, 0, 0, 0.5);
asserts.isapprox(campos(ax), [0 0 15], 1e-9);
asserts.isapprox(camtarget(ax), [0 0 -15], 1e-9);
%=============================================================================
% an orthographic camera moved sideways: the decorations are measured with the plot box at
% its default place, and the plot box gives them that room
f = figure('Visible', 'off', 'Position', [338 144 859 517]);
moves = [0.3 141.283 140.6; 0.6 253.261 252.6];
for k = 1:size(moves, 1)
  ax2 = axes(f);
  surf(ax2, peaks(20));
  view(ax2, -37.5, 30);
  drawnow();
  camdolly(ax2, moves(k, 1), 0, 0);
  drawnow();
  set(ax2, 'Units', 'pixels');
  asserts.isapprox(ax2.Position([1 3]), [moves(k, 2), 778.395 - moves(k, 2)], 0, 0.01);
  asserts.isapprox(ax2.TightInset(1), moves(k, 3), 0, 0.05);
  delete(ax2);
end
% the automatic limits of a camera aimed by hand are chosen for the rulers in that box too
targets = [25 10 0 293.05 485.35; 10 10 8 112.67 665.73; 30 30 5 112.67 665.73];
for k = 1:size(targets, 1)
  ax2 = axes(f);
  surf(ax2, peaks(20));
  view(ax2, -37.5, 30);
  drawnow();
  camtarget(ax2, targets(k, 1:3));
  drawnow();
  asserts.isequal(ax2.ZLim, [-8 8]);
  set(ax2, 'Units', 'pixels');
  asserts.isapprox(ax2.Position([1 3]), targets(k, 4:5), 0, 0.01);
  delete(ax2);
end
close(f);
%=============================================================================
% in perspective, a camera moved by hand off the centre of the box measures its rulers with
% the view angle the limits chosen for the camera aimed at the centre give it; the box the
% camera was moved from sets where it stands
priorZLim = {[], [-6.3605 10], [-20 20], [-6.3605 7.556]};
heights = [517 525];
expectedZLim = {[-6.360502380140244 10], [-6.360502380140244 10], [-6.360502380140244 10], [-8 8]; ...
  [-8 8], [-6.360502380140244 10], [-6.360502380140244 10], [-8 8]};
expectedAngle = [10.6503499 11.8986053 8.1828381 12.3897626; ...
  11.8986044 11.8986053 8.1828381 12.3897626];
for h = 1:numel(heights)
  for k = 1:numel(priorZLim)
    f = figure('Visible', 'off', 'Position', [338 144 859 heights(h)]);
    ax = axes(f);
    surf(ax, peaks(20));
    drawnow();
    if ~isempty(priorZLim{k})
      ax.ZLim = priorZLim{k};
      drawnow();
    end
    camproj(ax, 'perspective');
    camdolly(ax, 0.15, 0.1, 0);
    ax.ZLimMode = 'auto';
    drawnow();
    asserts.isapprox(ax.ZLim, expectedZLim{h, k}, 1e-12);
    asserts.isapprox(ax.CameraViewAngle, expectedAngle(h, k), 1e-6);
    close(f);
  end
end
%=============================================================================
asserts.checkerror('camdolly(gca(), ''a'', 0, 0)', getString(message('Nelson:graphics:invalidCamOffset')));
asserts.checkerror('camdolly(gca(), 1, 0, 0, ''bad'')', getString(message('Nelson:camdolly:invalidTargetMode')));
msg = getString(message('Nelson:camdolly:invalidCoordSys'));
asserts.checkerror('camdolly(gca(), 1, 0, 0, ''fixtarget'', ''bad'')', msg);
close all;
