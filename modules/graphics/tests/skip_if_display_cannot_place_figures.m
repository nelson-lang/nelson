%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function skip_if_display_cannot_place_figures(reason, waitSeconds)
  % Visible-figure geometry and pixel-readback tests need the OS to place and
  % size a window close to the request. During a long run the display can
  % sleep, lock or switch monitor, after which windows open off-screen or
  % collapsed (a 400x300 request comes back near 78x364 or at a large negative
  % position). That is an environment fault, not a Nelson defect: the same
  % tests pass on a live display, so skip instead of failing.
  % The bounds are loose on purpose: a window manager nudging the position or
  % a scaled display answering 398x298 never trips them, and any unexpected
  % read-back lets the test run so the guard never hides a real failure.
  if nargin < 1
    reason = 'figure placement';
  end
  if nargin < 2
    % a native window reports about one second after it opens, later when its page loads cold
    waitSeconds = 10;
  end
  requested = [100 100 400 300];
  probe = figure('Visible', 'on', 'Position', requested);
  cleaner = onCleanup(@() close(probe)); %#ok<NLS0004>
  drawnow();
  hasWindow = native_window_reported(probe, waitSeconds);
  placed = nelson.graphics.internal.figureNativeGeometry(probe);
  % No native figure window at all (offscreen rendering, e.g. a batch run of
  % the advanced terminal opens no figure window): the on-screen
  % placement and pixel-readback checks cannot run, so skip rather than fail.
  skip_testsuite(~hasWindow, ...
    ['Display cannot place figures (', reason, '): no native figure window.']);
  degraded = false;
  if isnumeric(placed) && numel(placed) == 4 && all(isfinite(placed))
    collapsed = placed(3) < 0.5 * requested(3) || placed(4) < 0.5 * requested(4);
    offScreen = placed(1) < -100 || placed(2) < -100;
    unplaced = any(abs(placed(1:2) - requested(1:2)) > 80);
    degraded = collapsed || offScreen || unplaced;
  end
  skip_testsuite(degraded, ...
    ['Display cannot place figures (', reason, '): requested [', ...
    num2str(requested), '] but the window opened at [', num2str(placed), ']']);
end
%=============================================================================
function reported = native_window_reported(probe, waitSeconds)
  % A native window reports its place a moment after it opens: a test that reads
  % that place gives it waitSeconds to come before it is taken as missing.
  started = tic();
  reported = ~isempty(nelson.graphics.internal.figureNativeGeometry(probe));
  while ~reported && toc(started) < waitSeconds
    pause(0.05);
    drawnow();
    reported = ~isempty(nelson.graphics.internal.figureNativeGeometry(probe));
  end
end
%=============================================================================
