%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function skip_if_screen_scaled()
  % Tick counts measured at a screen scale of 100 %: a scaled screen rounds the line
  % height to device pixels (test_ytick_density_screen_scale covers it).
  f = figure('Visible', 'off');
  ratio = f.DevicePixelRatio;
  close(f);
  skip_testsuite(abs(ratio - 1) > 1e-9, 'Tick counts measured at a screen scale of 100 percent.');
end
