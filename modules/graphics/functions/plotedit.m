%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = plotedit(varargin)
  % plotedit, plotedit(state), plotedit(fig), plotedit(fig, state),
  % tf = plotedit('isactive'), tf = plotedit(fig, 'isactive')
  % turns the plot edit mode of a figure on, off or toggles it (state 'on', 'off' or
  % 'toggle', toggle by default); in the figure window, a click then selects the
  % object under it, Shift adds or takes it away, a box drawn selects the objects
  % inside it. It ends the zoom, pan, rotate, data cursor and brush modes.
  narginchk(0, 2);
  nargoutchk(0, 1);
  [fig, state] = ploteditArguments(varargin);
  if strcmp(state, 'isactive')
    modes = nelson.graphics.internal.interactionMode(fig);
    varargout{1} = strcmp(modes.Mode, 'plotedit');
    return;
  end
  if nargout > 0
    error('Nelson:plotedit:outputNotAllowed', ...
      'Do not specify an output argument with these input arguments.');
  end
  if ~any(strcmp(state, {'on', 'off', 'toggle'}))
    error('Nelson:plotedit:invalidState', 'Invalid state for plotedit command.');
  end
  applyState(fig, state);
end
%=============================================================================
function applyState(fig, state)
  before = plotedit(fig, 'isactive');
  nelson.graphics.internal.interactionMode(fig, 'plotedit', state);
  after = plotedit(fig, 'isactive');
  if after && ~before
    % turning the mode on selects the current axes
    ax = get(fig, 'CurrentAxes');
    if ~isempty(ax) && isgraphics(ax)
      set(ax, 'Selected', 'on');
      set(fig, 'CurrentObject', ax);
      setappdata(fig, 'PlotEditSelection', ax);
    end
  elseif before && ~after
    ploteditDeselect(fig);
  end
end
%=============================================================================
function ploteditDeselect(fig)
  % turning the mode off takes away the selection it made
  if ~isappdata(fig, 'PlotEditSelection')
    return;
  end
  selection = getappdata(fig, 'PlotEditSelection');
  rmappdata(fig, 'PlotEditSelection');
  selection = selection(isgraphics(selection));
  if ~isempty(selection)
    set(selection, 'Selected', 'off');
  end
end
%=============================================================================
function [fig, state] = ploteditArguments(args)
  fig = [];
  state = 'toggle';
  for k = 1:numel(args)
    value = args{k};
    if (ischar(value) && isrow(value)) || isStringScalar(value)
      state = lower(char(value));
    elseif isscalar(value) && isgraphics(value, 'figure')
      fig = value;
    else
      error('Nelson:plotedit:invalidState', 'Invalid state for plotedit command.');
    end
  end
  if isempty(fig)
    fig = gcf();
  end
end
%=============================================================================
