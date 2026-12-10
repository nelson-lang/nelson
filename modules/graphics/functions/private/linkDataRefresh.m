%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function linkDataRefresh(f)
  % the linked charts of the figure take the current values of their sources; a
  % source that no longer evaluates leaves its chart as it is
  charts = findall(f, '-property', 'YDataSource');
  for k = 1:numel(charts)
    args = {};
    for name = {'XData', 'YData', 'ZData'}
      [changed, value] = sourceValue(charts(k), name{1});
      if changed
        args = [args, name, {value}]; %#ok<AGROW>
      end
    end
    if ~isempty(args)
      set(charts(k), args{:});
    end
  end
end
%=============================================================================
function [changed, value] = sourceValue(chart, name)
  % the value of the source of one data property, when it evaluates to new data
  changed = false;
  value = [];
  source = [name, 'Source'];
  if ~isprop(chart, source) || isempty(strtrim(char(get(chart, source))))
    return;
  end
  try
    value = evalin('base', char(get(chart, source)));
  catch
    return;
  end
  changed = ~isequal(value, get(chart, name));
end
%=============================================================================
