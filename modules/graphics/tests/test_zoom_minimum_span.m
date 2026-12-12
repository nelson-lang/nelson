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
% A zoom in stops at a span of 99 eps of the largest limit, centred, whether
% it comes from zoom, from the page (wheel, box) or in 3-D; a zoom keeps the
% proportions of an axes with a fixed aspect ratio.
%=============================================================================
function test_zoom_minimum_span()
  f = figure('Visible', 'off');
  ax = axes(f);
  plot(ax, 0:10, 0:10);
  for k = 1:40
    zoom(ax, 10);
  end
  checkMinimum(ax.XLim, 5);
  checkMinimum(ax.YLim, 5);
  % a zoom out leaves it
  zoom(ax, 0.5);
  assert_istrue(diff(ax.XLim) > 99 * eps * 5 * 1.5);
  % from the page: wheel steps and a box
  ax.XLim = [0 10];
  ax.YLim = [-7 -6];
  for k = 1:30
    act(f, ax, struct('action', 'zoom', 'factor', 10));
  end
  checkMinimum(ax.XLim, 5);
  checkMinimum(ax.YLim, -6.5);
  ax.XLim = [1e6 1e6 + 1e-6];
  act(f, ax, struct('action', 'zoom', 'regionXFrac', [0.5 0.5 + 1e-9], 'regionYFrac', [0 1]));
  assert_istrue(diff(ax.XLim) >= 99 * eps * 1e6 - 2 * eps(1e6));
  % a span larger than the minimum is kept
  ax.XLim = [0 10];
  zoom(ax, 4);
  assert_isequal(ax.XLim, [3.75 6.25]);
  % 3-D
  clf(f);
  ax = axes(f);
  surf(ax, peaks(5));
  for k = 1:30
    act(f, ax, struct('action', 'zoom', 'factor', 10));
  end
  limits = ax.ZLim;
  assert_istrue(all(isfinite(limits)) && diff(limits) > 0);
  assert_istrue(diff(limits) >= 99 * eps * max(abs(limits)) - 2 * eps(max(abs(limits))));
  % a fixed aspect ratio: both dimensions zoom by the same factor
  clf(f);
  ax = axes(f);
  plot(ax, 0:10, 0:10);
  axis(ax, 'equal');
  before = [diff(ax.XLim) diff(ax.YLim)];
  zoom(ax, 2);
  assert_isapprox([diff(ax.XLim) diff(ax.YLim)], before / 2, 1e-12);
  assert_isequal(ax.YLim, [2.5 7.5]);
  close(f);
end
%=============================================================================
function checkMinimum(limits, centre)
  % limits are rounded to doubles: a step of the largest one either way
  least = 99 * eps * max(abs(limits));
  assert_istrue(diff(limits) >= least - 2 * eps(max(abs(limits))));
  assert_istrue(diff(limits) <= least * 1.1);
  assert_isapprox(mean(limits), centre, 1e-12);
end
%=============================================================================
function act(f, ax, request)
  request.axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
  nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(request));
end
%=============================================================================
