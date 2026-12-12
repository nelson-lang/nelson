%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function choice = menu(varargin)
  % choice = menu(message, options) or menu(message, opt1, ..., optn): index of the button
  % pressed in a dialog box, 0 when the dialog box is closed
  if nargin < 2
    % nothing to choose from: no dialog box
    fprintf('menu: no options to choose from.\n');
    choice = 0;
    return
  end
  message = menuMessage(varargin{1});
  options = menuOptions(varargin(2:end));
  if isempty(options)
    fprintf('menu: no options to choose from.\n');
    choice = 0;
    return
  end
  fig = menuDialog(message, options);
  uiwait(fig);
  choice = 0;
  if isgraphics(fig)
    choice = getappdata(fig, 'MenuChoice');
    delete(fig);
  end
end
%=============================================================================
function message = menuMessage(message)
  if isstring(message) && isscalar(message)
    message = char(message);
  end
  if ~ischar(message) || ~(isrow(message) || isempty(message))
    error('Nelson:menu:invalidMessage', 'Message must be a character vector or a string scalar.');
  end
end
%=============================================================================
function options = menuOptions(args)
  if isscalar(args) && (iscell(args{1}) || isstring(args{1}))
    args = cellstr(args{1});
  end
  options = cellfun(@optionText, args, 'UniformOutput', false);
end
%=============================================================================
function option = optionText(option)
  if isstring(option) && isscalar(option)
    option = char(option);
  end
  if ~ischar(option) || ~(isrow(option) || isempty(option))
    msg = 'Options must be character vectors, string scalars, a cell array of character vectors or a string array.';
    error('Nelson:menu:invalidOption', msg);
  end
end
%=============================================================================
function fig = menuDialog(message, options)
  % margins, gaps and paddings of the reference layout, in pixels
  margin = 10;
  gap = 5;
  fig = figure('Visible', 'off', 'Name', 'MENU', 'NumberTitle', 'off', 'MenuBar', 'none', ...
  'ToolBar', 'none', 'Resize', 'off', 'Units', 'pixels', 'HandleVisibility', 'callback', ...
  'IntegerHandle', 'off', 'CloseRequestFcn', @(src, ~) menuClosed(src));
  setappdata(fig, 'MenuChoice', 0);
  label = uicontrol(fig, 'Style', 'text', 'String', message, 'Units', 'pixels', ...
  'HorizontalAlignment', 'center');
  textExtent = label.Extent;
  n = numel(options);
  buttons = gobjects(1, n);
  buttonWidth = 0;
  buttonHeight = 0;
  for k = 1:n
    buttons(k) = uicontrol(fig, 'Style', 'pushbutton', 'String', options{k}, 'Units', 'pixels', ...
    'Callback', @(~, ~) menuChosen(fig, k));
    extent = buttons(k).Extent;
    buttonWidth = max(buttonWidth, extent(3) + 22);
    buttonHeight = max(buttonHeight, extent(4) + 12);
  end
  textWidth = max(textExtent(3), 120);
  % the first option on top, the message above it
  for k = 1:n
    y = margin + (n - k) * (buttonHeight + gap);
    buttons(k).Position = [margin, y, buttonWidth, buttonHeight];
  end
  textY = margin + n * (buttonHeight + gap);
  label.Position = [margin, textY, textWidth, textExtent(4)];
  width = max(textWidth, buttonWidth) + 2 * margin;
  height = textY + textExtent(4) + margin;
  screen = get(groot, 'ScreenSize');
  fig.Color = label.BackgroundColor;
  fig.Position = [30, screen(4) - 60 - height, width, height];
  fig.Visible = 'on';
end
%=============================================================================
function menuChosen(fig, k)
  if isgraphics(fig)
    setappdata(fig, 'MenuChoice', k);
    uiresume(fig);
  end
end
%=============================================================================
function menuClosed(fig)
  % closing the dialog box answers 0
  setappdata(fig, 'MenuChoice', 0);
  uiresume(fig);
  delete(fig);
end
%=============================================================================
