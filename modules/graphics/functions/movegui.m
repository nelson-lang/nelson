%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function movegui(varargin)
  if nargin > 2
    error('Nelson:movegui:unrecognizedPosition', 'Unrecognized position.');
  end
  args = convertStringToCharArgs(varargin);
  [fig, where] = moveguiArguments(args);
  units = get(fig, 'Units');
  set(fig, 'Units', 'pixels');
  cleanup = onCleanup(@() set(fig, 'Units', units));
  set(fig, 'Position', moveguiPosition(get(fig, 'Position'), where, decorationHeight(fig)));
end
%=============================================================================
function [fig, where] = moveguiArguments(args)
  where = 'onscreen';
  target = [];
  if numel(args) == 2
    if ~isGraphicsArgument(args{1})
      error('Nelson:movegui:unrecognizedInput', 'Unrecognized input argument.');
    end
    target = args{1};
    where = args{2};
  elseif numel(args) == 1 && isGraphicsArgument(args{1})
    target = args{1};
  elseif numel(args) == 1
    where = args{1};
  end
  fig = moveguiFigure(target);
  where = moveguiWhere(where);
end
%=============================================================================
function fig = moveguiFigure(target)
  if isempty(target)
    fig = gcf();
  else
    fig = ancestor(target, 'figure');
  end
  if isempty(fig)
    error('Nelson:movegui:unrecognizedInput', 'Unrecognized input argument.');
  end
end
%=============================================================================
function where = moveguiWhere(where)
  if isnumeric(where)
    if numel(where) ~= 2 || ~isreal(where) || ~all(isfinite(where))
      error('Nelson:movegui:unrecognizedInput', 'Unrecognized input argument.');
    end
    where = double(where(:)');
    return
  end
  names = {'north', 'south', 'east', 'west', 'northeast', 'northwest', ...
    'southeast', 'southwest', 'center', 'onscreen'};
  if ~(ischar(where) && any(strcmpi(where, names)))
    error('Nelson:movegui:unrecognizedPosition', 'Unrecognized position.');
  end
  where = lower(where);
end
%=============================================================================
function tf = isGraphicsArgument(value)
  tf = isscalar(value) && ~ischar(value) && isgraphics(value);
  if ~tf && isnumeric(value) && isscalar(value)
    error('Nelson:movegui:unrecognizedInput', 'Unrecognized input argument.');
  end
end
%=============================================================================
function height = decorationHeight(fig)
  % title bar, menu bar and toolbar above the figure area, in pixels
  menu = strcmp(get(fig, 'MenuBar'), 'figure');
  toolbar = get(fig, 'ToolBar');
  showsToolbar = strcmp(toolbar, 'figure') || (strcmp(toolbar, 'auto') && menu);
  height = 23 + 22 * menu + 27 * showsToolbar;
end
%=============================================================================
function position = moveguiPosition(position, where, decoration)
  % the window keeps 8 pixels from the screen edges; 'onscreen' keeps 46
  screen = get(groot, 'ScreenSize');
  screen(1:2) = screen(1:2) - 1;
  margin = 8;
  if isnumeric(where)
    position(1:2) = offsetPosition(position, where, decoration, screen, margin);
  elseif strcmp(where, 'onscreen')
    position = onScreenPosition(position, decoration, screen, margin);
  else
    position(1:2) = namedPosition(position, where, decoration, screen, margin);
  end
end
%=============================================================================
function xy = offsetPosition(position, offset, decoration, screen, margin)
  % a positive offset counts from the left or bottom edge, a negative one from the right or top
  near = screen(1:2) + 1 + margin + offset;
  far = screen(1:2) + screen(3:4) - margin + offset - position(3:4) + 1 - [0, decoration];
  xy = round(far);
  xy(offset >= 0) = round(near(offset >= 0));
end
%=============================================================================
function xy = namedPosition(position, where, decoration, screen, margin)
  w = position(3);
  h = position(4) + decoration;
  left = screen(1) + 1 + margin;
  right = screen(1) + screen(3) - margin - w + 1;
  bottom = screen(2) + 1 + margin;
  top = screen(2) + screen(4) - margin - h + 1;
  middle = screen(1:2) + (screen(3:4) - [w, h]) / 2 + 1;
  xs = struct('west', left, 'east', right, 'center', middle(1));
  ys = struct('south', bottom, 'north', top, 'center', middle(2));
  horizontal = 'center';
  vertical = 'center';
  for side = {'east', 'west'}
    if endsWith(where, side{1})
      horizontal = side{1};
    end
  end
  for side = {'north', 'south'}
    if startsWith(where, side{1})
      vertical = side{1};
    end
  end
  xy = [xs.(horizontal), ys.(vertical)];
end
%=============================================================================
function position = onScreenPosition(position, decoration, screen, margin)
  % a window larger than the screen is shrunk; the left and top edges win
  gap = 46;
  position(3) = min(position(3), screen(3) - 2 * margin);
  position(4) = min(position(4), screen(4) - 2 * margin - decoration);
  position(1) = min(position(1), screen(1) + screen(3) - gap - position(3) + 1);
  position(1) = max(position(1), screen(1) + gap + 1);
  position(2) = max(position(2), screen(2) + gap + 1);
  position(2) = min(position(2), screen(2) + screen(4) - gap - decoration - position(4) + 1);
end
%=============================================================================
