%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function addToolbarExplorationButtons(fig)
  % addToolbarExplorationButtons(fig)
  % puts zoom in, zoom out, pan, rotate, data cursor and brushing tools in the
  % toolbar of the figure, each one showing and turning its mode
  narginchk(1, 1);
  checkFigure(fig);
  bars = findall(fig, 'Type', 'uitoolbar', 'Tag', 'FigureToolBar');
  if isempty(bars)
    bar = uitoolbar(fig, 'Tag', 'FigureToolBar', 'HandleVisibility', 'off');
  else
    bar = bars(1);
  end
  specs = exploration_tool_specs();
  for k = 1:size(specs, 1)
    if isempty(findall(bar, 'Tag', specs{k, 1}))
      uitoggletool(bar, 'Tag', specs{k, 1}, 'Tooltip', specs{k, 2}, 'Icon', specs{k, 3}, ...
        'OnCallback', specs{k, 4}, 'OffCallback', specs{k, 5}, 'HandleVisibility', 'off');
    end
  end
end
%=============================================================================
function checkFigure(fig)
  if ~(isscalar(fig) && isgraphics(fig, 'figure'))
    error('Nelson:graphics:expectedFigure', 'Figure object expected.');
  end
end
%=============================================================================
