%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function enableLegacyExplorationModes(fig)
  % enableLegacyExplorationModes(fig)
  % Turns UseLegacyExplorationModes on for the zoom, pan, rotation and brushing
  % mode objects of a figure; it cannot be turned off afterwards.
  narginchk(1, 1);
  nargoutchk(0, 0);
  if ~isscalar(fig) || ~isgraphics(fig, 'figure')
    error('Nelson:graphics:scalarFigureExpected', 'A scalar figure object expected.');
  end
  modes = {ZoomObject.forFigure(fig), PanObject.forFigure(fig), ...
    RotateObject.forFigure(fig), BrushObject.forFigure(fig)};
  for k = 1:numel(modes)
    modes{k}.UseLegacyExplorationModes = 'on';
  end
end
%=============================================================================
