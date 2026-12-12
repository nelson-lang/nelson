%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = ginput(n)
  % [x, y, button] = ginput(n): points clicked in the current figure, in the data
  % units of the axes clicked (the current axes for a key). Stops after n points,
  % or on Return. Backspace and Delete remove the last point. button is 1, 2 or 3
  % for the left, middle and right mouse buttons, or the character code of a key.
  narginchk(0, 1);
  nargoutchk(0, 3);
  if nargin < 1
    count = Inf;
  else
    count = ginputCount(n);
  end
  fig = gcf();
  previousPointer = fig.Pointer;
  fig.Pointer = 'crosshair';
  restore = onCleanup(@() ginputRestorePointer(fig, previousPointer));
  points = ginputCollect(fig, count);
  varargout = ginputOutputs(points, nargout);
end
%=============================================================================
% One row [x, y, button] per point.
function points = ginputCollect(fig, count)
  points = zeros(0, 3);
  done = false;
  while size(points, 1) < count && ~done
    [points, done] = ginputStep(fig, points);
  end
end
%=============================================================================
function [points, done] = ginputStep(fig, points)
  [action, code, ax] = ginputNextInput(fig, points);
  done = strcmp(action, 'stop');
  switch action
    case 'remove'
      points = points(1:max(0, end - 1), :);
    case 'add'
      points = [points; ginputPoint(fig, ax), code];
  end
end
%=============================================================================
function outputs = ginputOutputs(points, count)
  if count <= 1
    outputs = {points(:, 1:2)};
  else
    outputs = {points(:, 1), points(:, 2), points(:, 3)};
    outputs = outputs(1:count);
  end
end
%=============================================================================
function count = ginputCount(n)
  mustBeNumeric(n);
  if ~isscalar(n) || ~isreal(n) || n < 0 || (isfinite(n) && n ~= fix(n))
    error('Nelson:ginput:invalidCount', 'Number of points must be a nonnegative integer.');
  end
  count = double(n);
end
%=============================================================================
% Waits for the next press: 'add' a point with its code and axes, 'remove' the
% last one, 'stop', or 'skip' a key with no character.
function [action, code, ax] = ginputNextInput(fig, points)
  try
    key = waitforbuttonpress();
  catch err
    ginputCheckFigure(fig);
    rethrow(err);
  end
  ginputCheckFigure(fig);
  ax = fig.CurrentAxes;
  if key
    [action, code] = ginputKeyAction(fig.CurrentCharacter);
    return
  end
  action = 'add';
  code = ginputButton(fig.SelectionType, points);
  hitAxes = nelson.graphics.internal.figurePointerState(fig).HitAxes;
  if ~isempty(hitAxes)
    ax = hitAxes;
  end
end
%=============================================================================
% Return stops, Backspace and Delete remove the last point, any other key adds
% a point with its character code.
function [action, code] = ginputKeyAction(character)
  action = 'add';
  code = 0;
  if isempty(character)
    action = 'skip';
    return
  end
  code = double(character(1));
  if code == 13
    action = 'stop';
  elseif code == 8 || code == 127
    action = 'remove';
  end
end
%=============================================================================
function ginputCheckFigure(fig)
  if ~isgraphics(fig)
    error('Nelson:ginput:figureDeleted', 'Interrupted by figure deletion.');
  end
end
%=============================================================================
function point = ginputPoint(fig, ax)
  if isempty(ax)
    point = fig.CurrentPoint;
  else
    point = ax.CurrentPoint(1, 1:2);
  end
end
%=============================================================================
function code = ginputButton(selectionType, points)
  switch selectionType
    case 'extend'
      code = 2;
    case 'alt'
      code = 3;
    case 'open'
      % a double click repeats the button of its first click
      code = 1;
      if ~isempty(points)
        code = points(end, 3);
      end
    otherwise
      code = 1;
  end
end
%=============================================================================
function ginputRestorePointer(fig, pointer)
  if isgraphics(fig)
    set(fig, 'Pointer', pointer);
  end
end
%=============================================================================
