%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function targets = linkPropTargets(objects)
  % the graphics objects of a link, as a row
  if isempty(objects)
    targets = gobjects(1, 0);
    return
  end
  if ~all(isgraphics(objects))
    error('Nelson:linkprop:invalidTargets', 'Targets must be valid graphics objects.');
  end
  targets = reshape(objects, 1, []);
end
%=============================================================================
