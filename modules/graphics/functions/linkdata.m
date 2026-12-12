%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = linkdata(varargin)
  % linkdata, linkdata on, linkdata off, linkdata toggle, linkdata(fig, state),
  % ld = linkdata(fig)
  % links the charts of a figure to the workspace variables they show: turning it on
  % finds, for each chart without data sources, the base workspace variables equal to
  % its data; then a change of those variables redraws the charts, and brushing a
  % chart brushes the other linked charts of the same variable
  narginchk(0, 2);
  nargoutchk(0, 1);
  [fig, state] = linkdataArguments(varargin);
  % without a state, a call with an output reads the link, one without toggles it
  if isempty(state) && nargout > 0
    varargout{1} = LinkDataObject(fig);
    return;
  elseif isempty(state)
    state = 'toggle';
  end
  switch state
    case 'on'
      linkDataEnable(fig, true);
    case 'off'
      linkDataEnable(fig, false);
    case 'toggle'
      linkDataEnable(fig, ~nelson.graphics.internal.linkDataEnabled(fig));
    case 'showdialog'
      % the reference shows a dialog of the links; the sources stay as they are
  end
  if nargout > 0
    varargout{1} = LinkDataObject(fig);
  end
end
%=============================================================================
function [fig, state] = linkdataArguments(args)
  fig = [];
  state = '';
  for k = 1:numel(args)
    value = args{k};
    if (ischar(value) && (isrow(value) || isempty(value))) || isStringScalar(value)
      state = lower(char(value));
      if ~any(strcmp(state, {'on', 'off', 'toggle', 'showdialog'}))
        error('Nelson:linkdata:invalidState', ...
          'State must be either ''on'', ''off'', ''toggle'' or ''showdialog''.');
      end
    elseif isscalar(value) && isgraphics(value, 'figure')
      fig = value;
    else
      error('Nelson:linkdata:invalidFigure', 'A figure is expected.');
    end
  end
  if isempty(fig)
    fig = gcf();
  end
end
%=============================================================================
