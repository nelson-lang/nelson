%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function obj = panInteraction(varargin)
  % obj = panInteraction()
  % obj = panInteraction('Dimensions', d)
  % d: the dimensions the pan changes,
  % ('x', 'y', 'z', 'xy', 'yz', 'xz' or 'xyz')
  % a drag that pans the axes; set it in ax.Interactions
  obj = AxesInteraction('pan', varargin{:});
end
%=============================================================================
