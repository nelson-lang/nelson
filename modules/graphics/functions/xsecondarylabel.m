%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function xsecondarylabel(varargin)
  % xsecondarylabel(label), xsecondarylabel('auto'), xsecondarylabel('Visible', 'on'|'off'),
  % xsecondarylabel(ax, ...): text past the end of the x ruler
  narginchk(1, 4);
  secondaryLabelSet('X', varargin);
end
%=============================================================================
