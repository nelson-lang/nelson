%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [fig, ax, args, optionPosition] = interactionModeTarget(args)
  % The figure and axes a mode function acts on, the arguments left after the
  % target and the position of the option among the inputs. Without a target
  % the current figure is used.
  fig = [];
  ax = [];
  optionPosition = 1;
  if ~isempty(args) && isscalar(args{1}) && ~isnumeric(args{1}) && isgraphics(args{1})
    target = args{1};
    if isgraphics(target, 'figure')
      fig = target;
    elseif isgraphics(target, 'axes') || isgraphics(target, 'polaraxes')
      ax = target;
      fig = ancestor(target, 'figure');
    else
      error('Nelson:graphics:expectedFigureOrAxes', 'A figure or axes handle is expected.');
    end
    args = args(2:end);
    optionPosition = 2;
  end
  if isempty(fig)
    fig = gcf();
  end
  if isempty(ax)
    ax = get(fig, 'CurrentAxes');
  end
end
%=============================================================================
