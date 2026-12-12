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
f = figure('Visible', 'off');
layout = tiledlayout(2, 2);
for index = 1:4
  ax = nexttile(layout);
  surface = surf(ax, peaks(15));
  surface.DisplayName = sprintf('Surface %d', index);
  colorbar(ax);
end
drawnow();
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
current = f.CurrentAxes;
profile('clear'); profile('on');
state = nelson.graphics.internal.webFigureState(handle);
profile('off');
stats = profile('info'); profile('clear');
asserts.isequal(sum(strcmp({stats.FunctionName}, 'nelson.graphics.internal.webFigureState')), 1);
asserts.isfalse(any(strcmp({stats.FunctionName}, 'graphics_object_get')));
asserts.isfalse(any(strcmp({stats.FunctionName}, 'isprop')));
asserts.isequal(numel(state.axes), 4);
asserts.isequal(f.CurrentAxes, current);
for index = 1:4
  entry = state.axes{index};
  ax = nelson.graphics.internal.webGraphicsHandle(entry.handle, 'object');
  asserts.isequal(entry.View, ax.View);
  asserts.isequal(entry.XLim, ax.XLim);
  asserts.isequal(entry.CameraPositionMode, ax.CameraPositionMode);
  asserts.isequal(entry.XGrid, char(ax.XGrid));
  asserts.isequal(numel(entry.objects), 1);
  object = entry.objects{1};
  asserts.isequal(object.visible, 'on');
  asserts.isequal(object.type, 'surface');
  asserts.isequal(object.LineStyle, '-');
end
asserts.isequal(nelson.graphics.internal.webFigureSnapshot(f).handle, handle);
empty = figure('Visible', 'off');
emptyState = nelson.graphics.internal.webFigureState(nelson.graphics.internal.webGraphicsHandle(empty, 'number'));
asserts.istrue(isempty(emptyState.axes));
asserts.istrue(isempty(empty.CurrentAxes));
nelson.graphics.internal.webFigureState(handle);
asserts.isequal(gcf(), empty);
for invalid = [NaN Inf -1 0.5]
  failed = false;
  try
    nelson.graphics.internal.webFigureState(invalid);
  catch
    failed = true;
  end
  asserts.istrue(failed);
end
close(empty);
nelson.graphics.internal.webFigureHistoryData(f, struct('undo', {{1}}, 'redo', {{}}));
asserts.istrue(nelson.graphics.internal.webFigureState(handle).canUndo);
close(f);
fresh = figure('Visible', 'off');
asserts.istrue(isempty(nelson.graphics.internal.webFigureHistoryData(fresh)));
asserts.isfalse(nelson.graphics.internal.webFigureState(nelson.graphics.internal.webGraphicsHandle(fresh, ...
  'number')).canUndo);
close(fresh);
