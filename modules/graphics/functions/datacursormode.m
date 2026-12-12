%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = datacursormode(varargin)
  % datacursormode option
  % datacursormode
  % datacursormode(fig, ...)
  % dcm = datacursormode(fig)
  % dcm = datacursormode

  narginchk(0, 2);
  nargoutchk(0, 1);
  [fig, option, optionPosition, explicitOption] = parseArguments(varargin);
  manager = DataCursorObject.forFigure(fig);
  % a figure asked for its manager with an output keeps its mode as it is
  if nargout == 0 || explicitOption
    nelson.graphics.internal.interactionMode(fig, 'datacursor', nextState(option, optionPosition));
  end
  if nargout > 0
    varargout{1} = manager;
  end
end
%=============================================================================
function [fig, option, optionPosition, explicitOption] = parseArguments(args)
  hasFigure = ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'figure');
  if numel(args) == 2 && ~hasFigure
    error('Nelson:datacursormode:invalidFigure', _('First argument must be a figure handle.'));
  end
  options = [{'toggle'}, args(1 + hasFigure:end)];
  option = options{end};
  optionPosition = 1 + hasFigure;
  explicitOption = numel(options) > 1;
  if hasFigure
    fig = args{1};
  else
    fig = gcf();
  end
end
%=============================================================================
function state = nextState(option, optionPosition)
  if ~((ischar(option) && isrow(option)) || isStringScalar(option))
    error('Nelson:datacursormode:invalidOption', _('Option must be ''on'', ''off'' or ''toggle''.'));
  end
  state = lower(convertStringsToChars(option));
  mustBeMember(state, {'on', 'off', 'toggle'}, optionPosition);
end
%=============================================================================
