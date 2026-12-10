%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = pan(varargin)
  % pan option
  % pan
  % pan(fig, ...)
  % pan(ax, ...)
  % p = pan(fig)

  narginchk(0, 2);
  nargoutchk(0, 1);
  [fig, ~, args, optionPosition] = interactionModeTarget(varargin);
  % a target asked for its mode object keeps its mode as it is
  if nargout == 0 || ~isempty(args)
    option = interactionModeOption(args, {'on', 'off', 'toggle', 'xon', 'yon'}, optionPosition);
    if any(strcmp(option, {'xon', 'yon'}))
      motions = struct('xon', 'horizontal', 'yon', 'vertical');
      __interaction_mode__(fig, 'PanMotion', motions.(option));
      option = 'on';
    end
    __interaction_mode__(fig, 'pan', option);
  end
  if nargout > 0
    varargout{1} = PanObject.forFigure(fig);
  end
end
%=============================================================================
