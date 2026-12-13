%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function graphicsCheckParentProperty(propertiesList)
  % A 'Parent' value in property pairs must be an axes, hggroup or hgtransform,
  % checked before anything is drawn.
  for k = 1:2:(numel(propertiesList) - 1)
    if ischar(propertiesList{k}) && strcmpi(propertiesList{k}, 'Parent')
      parent = propertiesList{k + 1};
      if ~isempty(parent) && ~(isscalar(parent) && (isgraphics(parent, 'axes') ...
          || isgraphics(parent, 'hggroup') || isgraphics(parent, 'hgtransform')))
        error('Nelson:graphics:invalidParentType', 'Parent must be an axes, hggroup or hgtransform object.');
      end
    end
  end
end
%=============================================================================
