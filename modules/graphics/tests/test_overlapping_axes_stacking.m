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
% Where axes overlap (an inset over a larger axes), the one drawn on top takes
% the click, the pick and the gesture; reordering Children changes which one.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
a1 = axes(f);
a2 = axes(f, 'Position', [0.6 0.6 0.25 0.25]);
drawnow();
nelson.graphics.internal.figureMouseEvent(f, 'press', [300 230], 'web');
nelson.graphics.internal.figureMouseEvent(f, 'release', [300 230], 'web');
assert_isequal(f.CurrentAxes, a2);
assert_isequal(hittest(f, [300 230]), a2);
% the page lists the axes in the order they are drawn, the top one last
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
axesList = dl.rotatableAxes;
if iscell(axesList)
  handles = cellfun(@(entry) entry.handle, axesList);
else
  handles = [axesList.handle];
end
assert_isequal(handles(end), nelson.graphics.internal.webGraphicsHandle(a2, 'number'));
% the larger axes brought to the top hides the inset
f.Children = [a1; a2];
drawnow();
nelson.graphics.internal.figureMouseEvent(f, 'press', [300 230], 'web');
nelson.graphics.internal.figureMouseEvent(f, 'release', [300 230], 'web');
assert_isequal(f.CurrentAxes, a1);
assert_isequal(hittest(f, [300 230]), a1);
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
axesList = dl.rotatableAxes;
if iscell(axesList)
  handles = cellfun(@(entry) entry.handle, axesList);
else
  handles = [axesList.handle];
end
assert_isequal(handles(end), nelson.graphics.internal.webGraphicsHandle(a1, 'number'));
close(f);
%=============================================================================
