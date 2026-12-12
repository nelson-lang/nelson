%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function dimensions = interactionDimensions(ax, kind)
  % The Dimensions of the interaction of that kind in ax.Interactions; 'xyz'
  % for the default interactions or when the set has none of that kind.
  dimensions = 'xyz';
  if ~isprop(ax, 'InteractionsMode') || strcmp(ax.InteractionsMode, 'auto')
    return;
  end
  interactions = ax.Interactions;
  if ~isa(interactions, 'AxesInteraction')
    return;
  end
  for k = 1:numel(interactions)
    if strcmp(interactions(k).Kind, kind)
      dimensions = char(interactions(k).Dimensions);
      return;
    end
  end
end
%=============================================================================
