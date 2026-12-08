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
% A reversed ZDir puts the automatic camera below the data and turns its up
% vector down: the drawing stays the same, z only runs the other way.
%=============================================================================
function test_axes_zdir_camera()
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  plot(ax, 1:10);
  drawnow();
  before = getframe(f);
  assert_isapprox(ax.CameraPosition, [5.5 5.5 17.3205], 1e-4);
  ax.ZDir = 'reverse';
  drawnow();
  assert_isapprox(ax.CameraPosition, [5.5 5.5 -17.3205], 1e-4);
  assert_isequal(ax.CameraUpVector, [0 1 0]);
  after = getframe(f);
  assert_isequal(after.cdata, before.cdata);
  view(ax, 3);
  drawnow();
  assert_isequal(ax.CameraUpVector, [0 0 -1]);
  assert_istrue(ax.CameraPosition(3) < 0);
  ax.ZDir = 'normal';
  drawnow();
  assert_isequal(ax.CameraUpVector, [0 0 1]);
  assert_istrue(ax.CameraPosition(3) > 0);
  delete(f);
end
%=============================================================================
