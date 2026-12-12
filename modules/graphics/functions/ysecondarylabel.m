%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function ysecondarylabel(varargin)
  % ysecondarylabel(label), ysecondarylabel('auto'), ysecondarylabel('Visible', 'on'|'off'),
  % ysecondarylabel(ax, ...): text past the end of the y ruler
  narginchk(1, 4);
  secondaryLabelSet('Y', varargin);
end
%=============================================================================
