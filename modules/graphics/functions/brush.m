%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = brush(varargin)
  % brush option
  % brush
  % brush(color)
  % brush(fig, ...)
  % b = brush(fig)
  % b = brush

  narginchk(0, 2);
  nargoutchk(0, 1);
  [fig, option, explicitOption] = parseArguments(varargin);
  manager = BrushObject.forFigure(fig);
  % a figure asked for its brush with an output keeps its mode as it is
  if nargout == 0 || explicitOption
    applyOption(manager, option);
  end
  if nargout > 0
    varargout{1} = manager;
  end
end
%=============================================================================
function [fig, option, explicitOption] = parseArguments(args)
  hasFigure = ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'figure');
  if numel(args) == 2 && ~hasFigure
    error('Nelson:brush:invalidFigure', _('First argument must be a figure handle.'));
  end
  options = [{'toggle'}, args(1 + hasFigure:end)];
  option = options{end};
  explicitOption = numel(options) > 1;
  if hasFigure
    fig = args{1};
  else
    fig = gcf();
  end
end
%=============================================================================
function applyOption(manager, option)
  % 'on', 'off' or 'toggle' set the mode; any other value is the brush color
  if (ischar(option) && isrow(option)) || isStringScalar(option)
    state = lower(convertStringsToChars(option));
    if any(strcmp(state, {'on', 'off', 'toggle'}))
      nelson.graphics.internal.interactionMode(manager.FigureHandle, 'brush', state);
      return;
    end
  end
  manager.Color = option;
end
%=============================================================================
