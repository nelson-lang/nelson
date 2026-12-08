%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws a polar scatter again after one of its properties is dot-set. The C++
% set builtin calls this with the scatter; its markers are drawn again from the
% live values.
function polarscatterRefresh(h)
  if numel(h) ~= 1 || ~isgraphics(h, 'scatter')
    return
  end
  state = h.UserData;
  if ~isstruct(state) || ~isfield(state, 'ChartType') || ~strcmp(state.ChartType, 'polarscatter')
    return
  end
  ax = h.Parent;
  [fig, previousDrawLater] = polarBeginDrawLater(ax);
  try
    if isfield(state, 'Renderer')
      for k = 1:numel(state.Renderer)
        if isgraphics(state.Renderer(k))
          delete(state.Renderer(k));
        end
      end
    end
    [renderer, state] = polarScatterRenderLines(ax, h, state);
    state.Renderer = renderer;
    h.UserData = state;
    axesState = polarGetState(ax, false);
    axesState.DataHandles = [axesState.DataHandles; renderer(:)];
    polarRefresh(ax, axesState, false, true);
    polarEndDrawLater(fig, previousDrawLater);
  catch exception
    polarEndDrawLater(fig, previousDrawLater);
    error(exception.message);
  end
end
%=============================================================================
