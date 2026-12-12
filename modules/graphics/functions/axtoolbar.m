%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = axtoolbar(varargin)
  % tb = axtoolbar()
  % tb = axtoolbar(target)
  % tb = axtoolbar(..., buttons)
  % tb = axtoolbar(..., name, value, ...)
  % [tb, btns] = axtoolbar(...)
  nargoutchk(0, 2);
  [target, buttons, args] = parseInputs(varargin);
  % a new toolbar replaces the one of the target, which is deleted
  tb = nelson.graphics.internal.newAxesToolbar(target);
  % it holds the chosen buttons only, the newest first as Children lists them
  set(tb, 'DefaultToolbar', 'off');
  btns = gobjects(numel(buttons), min(numel(buttons), 1));
  for k = 1:numel(buttons)
    btns(k) = builtinButton(tb, buttons{end + 1 - k});
  end
  if ~isempty(args)
    set(tb, args{:});
  end
  if nargout > 0
    varargout{1} = tb;
  end
  if nargout > 1
    varargout{2} = btns;
  end
end
%=============================================================================
function [target, buttons, args] = parseInputs(args)
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}) && isprop(args{1}, 'Toolbar')
    target = args{1};
    args(1) = [];
  else
    target = gca();
  end
  buttons = {};
  if mod(numel(args), 2) == 1
    buttons = checkButtons(args{1});
    args(1) = [];
  end
end
%=============================================================================
function names = checkButtons(value)
  % the chosen buttons in display order
  buttons = value;
  if ischar(buttons) || isstring(buttons)
    buttons = cellstr(buttons);
  end
  if ~iscellstr(buttons)
    error('Nelson:graphics:invalidToolbarButtons', ...
      'Buttons must be a character vector, a string array or a cell array of character vectors.');
  end
  order = {'export', 'brush', 'datacursor', 'rotate', 'pan', 'zoomin', 'zoomout', 'restoreview'};
  for k = 1:numel(buttons)
    if strcmpi(buttons{k}, 'zoom')
      error('Nelson:graphics:ambiguousToolbarButton', ...
        'zoom names two buttons: choose zoomin, zoomout or both.');
    end
    if ~any(strcmpi(buttons{k}, [order, {'default'}]))
      error('Nelson:graphics:unknownToolbarButton', 'Unknown toolbar button: %s.', buttons{k});
    end
  end
  if any(strcmpi(buttons, 'default'))
    names = order;
    return;
  end
  names = order(ismember(order, lower(buttons)));
end
%=============================================================================
function btn = builtinButton(tb, name)
  % a button that runs a mode or an action of the figure window, as its name says
  tooltips = struct('export', 'Export', 'brush', 'Brush data', 'datacursor', 'Data tips', ...
    'rotate', 'Rotate 3D', 'pan', 'Pan', 'zoomin', 'Zoom in', 'zoomout', 'Zoom out', ...
    'restoreview', 'Restore view');
  if strcmp(name, 'export')
    btn = exportDropdown(tb);
    return
  end
  isState = ~strcmp(name, 'restoreview');
  btn = nelson.graphics.internal.axtoolbarbtn(tb, isState);
  set(btn, 'Icon', name, 'Tag', name, 'Tooltip', tooltips.(name), 'ToolbarAction', name);
end
%=============================================================================
function dd = exportDropdown(tb)
  % the export dropdown: save as, copy as image, copy as vector graphic
  dd = nelson.graphics.internal.axtoolbarbtn(tb, 'dropdown');
  set(dd, 'Icon', 'export', 'Tag', 'export');
  items = {'copyvector', 'Copy as vector graphic'; 'copyimage', 'Copy as image'; 'saveas', 'Save as'};
  for k = 1:size(items, 1)
    btn = nelson.graphics.internal.axtoolbarbtn(dd, false);
    set(btn, 'Icon', items{k, 1}, 'Tag', items{k, 1}, 'Tooltip', items{k, 2}, 'ToolbarAction', items{k, 1});
  end
end
%=============================================================================
