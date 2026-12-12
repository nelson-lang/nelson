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
% Hovering an axes draws no frame in the web front end, as in the reference:
% the display list carries no highlight flag, whatever SelectionHighlight is.
% SelectionHighlight only governs the selection handles of plot edit mode.
f = figure('Visible', 'off');
assert_isequal(char(f.SelectionHighlight), 'on');
left = subplot(1, 2, 1); plot(1:3);
right = subplot(1, 2, 2); plot(3:-1:1);
drawnow();
frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isequal(numel(frame.rotatableAxes), 2);
assert_isfalse(isfield(axesEntry(frame, left), 'highlight'));
assert_isfalse(isfield(axesEntry(frame, right), 'highlight'));

left.SelectionHighlight = 'off';
f.SelectionHighlight = 'off';
drawnow();
frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isfalse(isfield(axesEntry(frame, left), 'highlight'));
assert_isfalse(isfield(axesEntry(frame, right), 'highlight'));
assert_isequal(char(left.SelectionHighlight), 'off');
assert_isequal(char(f.SelectionHighlight), 'off');
close(f);
%=============================================================================
% The root default applies to new axes, as in the reference.
set(0, 'DefaultAxesSelectionHighlight', 'off');
f = figure('Visible', 'off');
ax = axes('Parent', f);
assert_isequal(char(ax.SelectionHighlight), 'off');
set(0, 'DefaultAxesSelectionHighlight', 'on');
close(f);
%=============================================================================
function entry = axesEntry(frame, ax)
  boxes = frame.rotatableAxes;
  for index = 1:numel(boxes)
    if iscell(boxes)
      entry = boxes{index};
    else
      entry = boxes(index);
    end
    if entry.handle == nelson.graphics.internal.webGraphicsHandle(ax, 'number')
      return;
    end
  end
  error('No display list entry for the axes.');
end
%=============================================================================
