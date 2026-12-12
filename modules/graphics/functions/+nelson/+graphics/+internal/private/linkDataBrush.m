%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function linkDataBrush(f)
  % Linked brushing: the brushing of a chart of a linked figure goes to the charts
  % of every linked figure that show the same y variable with as many points.
  if ~nelson.graphics.internal.linkDataEnabled(f)
    return;
  end
  charts = findall(f, '-property', 'YDataSource');
  others = linkedCharts();
  for k = 1:numel(charts)
    source = strtrim(char(get(charts(k), 'YDataSource')));
    if isempty(source)
      continue;
    end
    for j = 1:numel(others)
      if sameVariable(charts(k), others(j), source)
        copyBrushing(charts(k), others(j));
      end
    end
  end
end
%=============================================================================
function tf = sameVariable(chart, other, source)
  % another chart of the same y variable with as many points
  tf = ~(other == chart) && strcmp(strtrim(char(get(other, 'YDataSource'))), source) && ...
    numel(get(other, 'YData')) == numel(get(chart, 'YData'));
end
%=============================================================================
function copyBrushing(chart, other)
  brushed = get(chart, 'BrushData');
  if ~isequal(get(other, 'BrushData'), brushed)
    set(other, 'BrushData', brushed, 'BrushColor', get(chart, 'BrushColor'));
  end
end
%=============================================================================
function charts = linkedCharts()
  figures = findall(groot, 'Type', 'figure');
  charts = gobjects(0);
  for k = 1:numel(figures)
    if nelson.graphics.internal.linkDataEnabled(figures(k))
      found = findall(figures(k), '-property', 'YDataSource');
      charts = [charts; found(:)]; %#ok<AGROW>
    end
  end
end
%=============================================================================
