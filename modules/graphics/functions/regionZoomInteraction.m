%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function obj = regionZoomInteraction(varargin)
  % obj = regionZoomInteraction()
  % obj = regionZoomInteraction('Dimensions', d)
  % d: the dimensions the box zooms,
  % ('x', 'y', 'z', 'xy', 'yz', 'xz' or 'xyz')
  % a drag that zooms into the box drawn (2-D axes); set it in ax.Interactions
  obj = AxesInteraction('regionzoom', varargin{:});
end
%=============================================================================
