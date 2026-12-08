%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws a polar histogram again after one of its properties is dot-set. The C++
% set builtin calls this with the histogram; its sectors are drawn again from the
% live values and the radial limits follow the new bin values.
function polarhistogramRefresh(h)
  if numel(h) ~= 1 || ~isgraphics(h, 'histogram')
    return
  end
  state = h.UserData;
  if ~isstruct(state) || ~isfield(state, 'ChartType') || ~strcmp(state.ChartType, 'polarhistogram')
    return
  end
  ax = h.Parent;
  [fig, previousDrawLater] = polarBeginDrawLater(ax);
  try
    for k = 1:numel(state.Patches)
      if isgraphics(state.Patches(k))
        delete(state.Patches(k));
      end
    end
    patches = polarHistogramPatches(ax, h);
    values = h.Values;
    edges = h.BinEdges;
    if isgraphics(state.LimitHandle)
      set(state.LimitHandle, 'ThetaData', edges(1:end - 1)', 'RData', values(:));
    end
    state.Values = values;
    state.BinEdges = edges;
    state.Patches = patches;
    h.UserData = state;
    if ~isempty(patches)
      patches(1).UserData = state;
    end
    polarRefresh(ax, polarGetState(ax, false), false, true);
    polarEndDrawLater(fig, previousDrawLater);
  catch exception
    polarEndDrawLater(fig, previousDrawLater);
    error(exception.message);
  end
end
%=============================================================================
