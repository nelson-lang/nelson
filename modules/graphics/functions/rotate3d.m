%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = rotate3d(varargin)
  % rotate3d option
  % rotate3d
  % rotate3d(fig, ...)
  % rotate3d(ax, ...)
  % r = rotate3d(fig)

  narginchk(0, 2);
  nargoutchk(0, 1);
  [fig, ~, args, optionPosition] = interactionModeTarget(varargin);
  % a target asked for its mode object keeps its mode as it is
  if nargout == 0 || ~isempty(args)
    option = interactionModeOption(args, {'on', 'off', 'toggle'}, optionPosition);
    nelson.graphics.internal.interactionMode(fig, 'rotate', option);
  end
  if nargout > 0
    varargout{1} = RotateObject.forFigure(fig);
  end
end
%=============================================================================
