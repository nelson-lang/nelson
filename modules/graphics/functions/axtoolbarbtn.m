%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function btn = axtoolbarbtn(varargin)
  % btn = axtoolbarbtn(tb)
  % btn = axtoolbarbtn(tb, style)
  % btn = axtoolbarbtn(tb, style, name, value, ...)
  narginchk(1, Inf);
  tb = varargin{1};
  checkToolbar(tb);
  [isState, args] = parseStyle(varargin(2:end));
  btn = nelson.graphics.internal.axtoolbarbtn(tb, isState);
  if ~isempty(args)
    try
      set(btn, args{:});
    catch ex
      delete(btn);
      rethrow(ex);
    end
  end
end
%=============================================================================
function checkToolbar(tb)
  if ~(isscalar(tb) && isgraphics(tb) && strcmp(tb.Type, 'axestoolbar'))
    error('Nelson:graphics:axesToolbarParent', 'Parent must be an axes toolbar.');
  end
  if strcmp(get(tb, 'DefaultToolbar'), 'on')
    error('Nelson:graphics:defaultAxesToolbar', ...
      'The default axes toolbar takes no button: create a toolbar with axtoolbar first.');
  end
end
%=============================================================================
function [isState, args] = parseStyle(args)
  % an odd count of arguments starts with the style
  isState = false;
  if mod(numel(args), 2) == 0
    return;
  end
  style = args{1};
  args(1) = [];
  if ~((ischar(style) || (isstring(style) && isscalar(style))) && ...
      any(strcmpi(style, {'push', 'state'})))
    error('Nelson:graphics:invalidToolbarButtonStyle', 'Style must be ''push'' or ''state''.');
  end
  isState = strcmpi(style, 'state');
end
%=============================================================================
