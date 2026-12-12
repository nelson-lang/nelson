%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function web_figure_history_apply(record, state)
  % Puts back the data tips, the brushing or the layout a history record kept: the
  % tips of the figure are made again, the brushable charts take their data and
  % marks, the moved objects their units and positions.
  f = nelson.graphics.internal.webGraphicsHandle(record.parent, 'object');
  if ~isgraphics(f)
    return;
  end
  if strcmp(record.kind, 'tips')
    applyTips(f, state);
  else
    applyBrush(state);
  end
end
%=============================================================================
function applyTips(f, state)
  delete(findall(f, 'Type', 'datatip'));
  for k = 1:numel(state)
    tip = state{k};
    chart = nelson.graphics.internal.webGraphicsHandle(tip.parent, 'object');
    if ~isgraphics(chart)
      continue;
    end
    if strcmp(tip.SnapToDataVertex, 'off')
      made = datatip(chart, 'DataIndex', tip.DataIndex, 'SnapToDataVertex', 'off', ...
        'InterpolationFactor', tip.InterpolationFactor);
    else
      made = datatip(chart, 'DataIndex', tip.DataIndex);
    end
    if strcmp(tip.LocationMode, 'manual')
      set(made, 'Location', tip.Location);
    end
    set(made, 'ModeTip_Hidden', tip.ModeTip);
  end
end
%=============================================================================
function applyBrush(state)
  for k = 1:numel(state)
    values = state{k};
    chart = nelson.graphics.internal.webGraphicsHandle(values.handle, 'object');
    if ~isgraphics(chart)
      continue;
    end
    values = rmfield(values, 'handle');
    args = [fieldnames(values)'; struct2cell(values)'];
    set(chart, args{:});
  end
end
%=============================================================================
