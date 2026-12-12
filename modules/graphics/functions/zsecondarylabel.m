%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function zsecondarylabel(varargin)
  % zsecondarylabel(label), zsecondarylabel('auto'), zsecondarylabel('Visible', 'on'|'off'),
  % zsecondarylabel(ax, ...): text past the end of the z ruler
  narginchk(1, 4);
  secondaryLabelSet('Z', varargin);
end
%=============================================================================
