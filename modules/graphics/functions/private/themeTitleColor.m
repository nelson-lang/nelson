%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function color = themeTitleColor(ax)
  % Text color of a title in the light or dark theme of the figure holding ax.
  color = [0.129411764705882, 0.129411764705882, 0.129411764705882];
  fig = ancestor(ax, 'figure');
  if ~isempty(fig) && strcmp(fig.Theme.BaseColorStyle, 'dark')
    color = [0.850980392156863, 0.850980392156863, 0.850980392156863];
  end
end
%=============================================================================
