%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function obj = dataTipInteraction(varargin)
  % obj = dataTipInteraction()
  % obj = dataTipInteraction('SnapToDataVertex', 'on' or 'off')
  % pointing or clicking a data point shows a data tip; set it in ax.Interactions
  obj = AxesInteraction('datatip', varargin{:});
end
%=============================================================================
