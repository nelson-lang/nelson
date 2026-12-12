%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function result = web_figure_history_record(kind, f, change)
  % Runs change, a function that changes the data tips ('tips'), the brushing
  % ('brush'), the layout ('layout') or both the layout and the data ('move') of the
  % figure f, and returns the record the figure history replays: the whole state of
  % the tips, of the brushable charts or of the positions of the objects plot edit
  % moves, before and after. No record when
  % nothing changed.
  before = historyState(kind, f);
  change();
  after = historyState(kind, f);
  result = struct();
  if ~isequal(before, after)
    result.record = struct('kind', kind, 'item', kind, 'parent', ...
      nelson.graphics.internal.webGraphicsHandle(f, 'number'), 'handle', -1, 'before', {before}, ...
      'after', {after}, 'props', struct());
  end
end
%=============================================================================
function state = historyState(kind, f)
  switch kind
    case 'tips'
      state = tipsState(f);
    case 'layout'
      state = layoutState(f);
    case 'move'
      state = [layoutState(f), brushState(f)];
    otherwise
      state = brushState(f);
  end
end
%=============================================================================
function state = layoutState(f)
  % each axes, legend, colorbar, text and annotation: its units and its position,
  % or its location when the location places it
  objects = [findall(f, 'Type', 'axes'); findall(f, 'Type', 'legend'); ...
    findall(f, 'Type', 'colorbar'); findall(f, 'Type', 'text'); ...
    findall(f, 'Type', 'lineshape'); findall(f, 'Type', 'arrowshape'); ...
    findall(f, 'Type', 'doubleendarrowshape'); findall(f, 'Type', 'textarrowshape'); ...
    findall(f, 'Type', 'rectangleshape'); findall(f, 'Type', 'ellipseshape'); ...
    findall(f, 'Type', 'textboxshape')];
  objects = objects(isgraphics(objects));
  state = cell(1, numel(objects));
  for k = 1:numel(objects)
    values = struct('handle', nelson.graphics.internal.webGraphicsHandle(objects(k), 'number'));
    if isprop(objects(k), 'Location') && ~any(strcmp(char(get(objects(k), 'Location')), ...
        {'none', 'manual'}))
      values.Location = char(get(objects(k), 'Location'));
    else
      values.Units = char(get(objects(k), 'Units'));
      values.Position = get(objects(k), 'Position');
    end
    state{k} = values;
  end
end
%=============================================================================
function state = tipsState(f)
  % each tip: its chart and where it sits on it
  tips = findall(f, 'Type', 'datatip');
  state = cell(1, numel(tips));
  for k = 1:numel(tips)
    tip = tips(k);
    state{k} = struct('parent', nelson.graphics.internal.webGraphicsHandle(get(tip, 'Parent'), 'number'), ...
      'DataIndex', get(tip, 'DataIndex'), ...
      'SnapToDataVertex', char(get(tip, 'SnapToDataVertex')), ...
      'InterpolationFactor', get(tip, 'InterpolationFactor'), ...
      'Location', char(get(tip, 'Location')), ...
      'LocationMode', char(get(tip, 'LocationMode')), ...
      'ModeTip', char(get(tip, 'ModeTip_Hidden')));
  end
end
%=============================================================================
function state = brushState(f)
  % each brushable chart: its marks and the data a brushing edit changes; lines and
  % surfaces made by line() and surface() are not brushed but a drag moves them
  primitives = [findall(f, 'Type', 'line'); findall(f, 'Type', 'surface')];
  if ~isempty(primitives)
    primitives = primitives(~isprop(primitives, 'BrushData'));
  end
  charts = [findall(f, '-property', 'BrushData'); primitives];
  charts = charts(isgraphics(charts));
  names = {'XData', 'YData', 'ZData', 'CData', 'SizeData', 'BrushData'};
  state = cell(1, numel(charts));
  for k = 1:numel(charts)
    values = struct('handle', nelson.graphics.internal.webGraphicsHandle(charts(k), 'number'));
    for n = 1:numel(names)
      if isprop(charts(k), names{n})
        values.(names{n}) = get(charts(k), names{n});
      end
    end
    state{k} = values;
  end
end
%=============================================================================
