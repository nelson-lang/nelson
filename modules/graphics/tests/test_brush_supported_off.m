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
% InteractionOptions.BrushSupported 'off': a box or a click of the brush leaves the
% axes, and what the figure had brushed, as they are.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Position', [0.1 40 / 300 0.8 200 / 300], 'XLim', [0 10], 'YLim', [0 100]);
hold(ax, 'on');
h = plot(ax, 1:10, (1:10) .^ 2);
drawnow();
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
box = struct('action', 'brush', 'axesHandle', axesHandle, 'mode', 'region', ...
  'regionXFrac', [0.25 0.45], 'regionYFrac', [0.75 1]);
nelson.graphics.internal.webFigureAction(handle, jsonencode(box));
assert_isequal(h.BrushData, uint8([0 0 1 1 0 0 0 0 0 0]));
options = ax.InteractionOptions;
options.BrushSupported = 'off';
ax.InteractionOptions = options;
% the page is told not to start a brush gesture on that axes
assert_isfalse(axesEntry(f, ax).brush);
box.regionXFrac = [0.75 0.95];
box.regionYFrac = [0 0.6];
nelson.graphics.internal.webFigureAction(handle, jsonencode(box));
assert_isequal(h.BrushData, uint8([0 0 1 1 0 0 0 0 0 0]));
click = struct('action', 'brush', 'axesHandle', axesHandle, 'mode', 'point', ...
  'x', 40 + 0.5 * 320, 'y', 40 + 0.25 * 200, 'extend', false);
nelson.graphics.internal.webFigureAction(handle, jsonencode(click));
assert_isequal(h.BrushData, uint8([0 0 1 1 0 0 0 0 0 0]));
% back on, the brush works again
options.BrushSupported = 'on';
ax.InteractionOptions = options;
assert_isfalse(isfield(axesEntry(f, ax), 'brush'));
nelson.graphics.internal.webFigureAction(handle, jsonencode(click));
assert_isequal(h.BrushData, uint8([0 0 0 0 1 0 0 0 0 0]));
close(f);
%=============================================================================
function entry = axesEntry(f, ax)
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  entry = [];
  axesList = frame.rotatableAxes;
  if ~iscell(axesList)
    axesList = num2cell(axesList);
  end
  for k = 1:numel(axesList)
    if axesList{k}.handle == nelson.graphics.internal.webGraphicsHandle(ax, 'number')
      entry = axesList{k};
    end
  end
end
%=============================================================================
