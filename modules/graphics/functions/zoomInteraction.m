%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function obj = zoomInteraction(varargin)
  % obj = zoomInteraction()
  % obj = zoomInteraction('Dimensions', d)
  % d: the dimensions the zoom changes,
  % ('x', 'y', 'z', 'xy', 'yz', 'xz' or 'xyz')
  % the wheel or a pinch zooms the axes; set it in ax.Interactions
  obj = AxesInteraction('zoom', varargin{:});
end
%=============================================================================
