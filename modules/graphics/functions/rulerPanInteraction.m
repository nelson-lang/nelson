%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function obj = rulerPanInteraction(varargin)
  % obj = rulerPanInteraction()
  % obj = rulerPanInteraction('Dimensions', d)
  % d: the dimensions whose rulers pan,
  % ('x', 'y', 'z', 'xy', 'yz', 'xz' or 'xyz')
  % a drag of an axis ruler that pans that axis alone; set it in ax.Interactions
  obj = AxesInteraction('rulerpan', varargin{:});
end
%=============================================================================
