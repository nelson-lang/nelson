%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function removeToolbarExplorationButtons(fig)
  % removeToolbarExplorationButtons(fig)
  % takes the exploration tools out of the toolbar of the figure
  narginchk(1, 1);
  if ~(isscalar(fig) && isgraphics(fig, 'figure'))
    error('Nelson:graphics:expectedFigure', 'Figure object expected.');
  end
  specs = exploration_tool_specs();
  for bar = reshape(findall(fig, 'Type', 'uitoolbar'), 1, [])
    for k = 1:size(specs, 1)
      delete(findall(bar, 'Tag', specs{k, 1}));
    end
    % the toolbar addToolbarExplorationButtons made goes once empty
    if strcmp(bar.Tag, 'FigureToolBar') && isempty(allchild(bar))
      delete(bar);
    end
  end
end
%=============================================================================
