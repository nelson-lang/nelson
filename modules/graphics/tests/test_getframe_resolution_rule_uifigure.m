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
% The capture rule of a figure holds for a uifigure: display resolution when it shows axes
% and no UI component, logical pixel size otherwise. The uifigure is shown or hidden.
%=============================================================================
figureSize = [560 420];
visible = {'on', 'off'};
for v = 1:2
  f = uifigure('Visible', visible{v}, 'Position', [100 100 figureSize]);
  ax = uiaxes(f, 'Position', [41 31 400 300]);
  plot(ax, 1:3);
  drawnow();
  scaledSize = round(figureSize * f.DevicePixelRatio);
  assert_isequal(frameSize(f), scaledSize);
  b = uibutton(f, 'Position', [460 20 80 22]);
  drawnow();
  assert_isequal(frameSize(f), figureSize);
  b.Visible = 'off';
  drawnow();
  assert_isequal(frameSize(f), scaledSize);
  close(f);
  %=============================================================================
  % a tiled layout of the uifigure
  f = uifigure('Visible', visible{v}, 'Position', [100 100 figureSize]);
  t = tiledlayout(f, 2, 2);
  ax = nexttile(t, 4);
  plot(ax, 1:3);
  drawnow();
  assert_isequal(frameSize(f), scaledSize);
  assert_isapprox(getpixelposition(ax, true), getpixelposition(ax), 1e-9);
  close(f);
  %=============================================================================
  % a tiled layout in a panel of the uifigure
  f = uifigure('Visible', visible{v}, 'Position', [100 100 figureSize]);
  panelPosition = [41 31 480 360];
  p = uipanel(f, 'Position', panelPosition, 'BorderType', 'none');
  t = tiledlayout(p, 2, 2);
  assert_isequal(t.Parent, p);
  ax = nexttile(t, 4);
  plot(ax, 1:3);
  drawnow();
  assert_isequal(frameSize(f), figureSize);
  inPanel = getpixelposition(ax);
  assert_isapprox(getpixelposition(ax, true), inPanel + [panelPosition(1:2) - 1, 0, 0], 1e-6);
  close(f);
end
%=============================================================================
function wh = frameSize(f)
  frame = getframe(f);
  wh = [size(frame.cdata, 2), size(frame.cdata, 1)];
end
%=============================================================================
