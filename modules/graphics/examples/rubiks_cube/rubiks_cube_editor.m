%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [rubik, painted] = rubiks_cube_editor(rubik, action)
  % Cube editor of the rubiks_cube example: paint the stickers on the
  % unfolded net with a palette of six colours and a blank.
  %
  % action is 'create' (palette controls, hidden), 'enter', 'leave' or
  % 'poll' (palette buttons and net clicks). painted is the colour just
  % painted on a sticker by 'poll', 0 otherwise.
  painted = 0;
  switch action
    case 'create'
      rubik = createPalette(rubik);
    case 'enter'
      rubik = enterEditor(rubik);
    case 'leave'
      rubik = leaveEditor(rubik);
    case 'poll'
      [rubik, painted] = pollEditor(rubik);
  end
end
%=============================================================================
function rubik = createPalette(rubik)
  % Six colours and the blank, then a button clearing the cube.
  rubik.editing = false;
  rubik.paintColor = 1;
  rubik.colorNames = {'yellow', 'orange', 'green', 'white', 'red', 'blue'};
  rubik.isCenter = sum(abs(rubik.model.stickerPos), 2)' == 1;
  rubik.swatches = gobjects(1, 7);
  for c = 1:7
    shade = rubik.palette(c, :);
    rubik.swatches(c) = uicontrol('Parent', rubik.figure, 'Style', 'pushbutton', ...
      'String', '', 'FontSize', 14, 'FontWeight', 'bold', 'Units', 'normalized', ...
      'BackgroundColor', shade, 'ForegroundColor', [1 1 1] * (shade * [0.3; 0.59; 0.11] < 0.55), ...
      'Position', [0.678 + (c - 1) * 0.036, 0.522, 0.032, 0.048], 'Visible', 'off', ...
      'UserData', false, 'Callback', @(src, evt) set(src, 'UserData', true));
  end
  rubik.clearButton = uicontrol('Parent', rubik.figure, 'Style', 'pushbutton', ...
    'String', 'Clear', 'FontSize', 10, 'FontWeight', 'bold', 'Units', 'normalized', ...
    'BackgroundColor', [0.15 0.18 0.26], 'ForegroundColor', [0.92 0.95 1.00], ...
    'Position', [0.93 0.522 0.055 0.048], 'Visible', 'off', 'UserData', false, ...
    'Callback', @(src, evt) set(src, 'UserData', true));
end
%=============================================================================
function rubik = enterEditor(rubik)
  % Paint the cube on the unfolded net; the centres keep their colours.
  rubik.editing = true;
  rubik.plan = [];
  set([rubik.swatches, rubik.clearButton], 'Visible', 'on');
  set(rubik.tokens, 'String', '');
  set(rubik.tokenMarker, 'Visible', 'off');
  set(rubik.buttons.edit, 'String', 'Done');
  set(rubik.stageCounter, 'String', 'EDITOR', 'Color', [0.62 0.70 0.86]);
  set(rubik.stageName, 'String', 'Paint your cube');
  rubik.camera.targetElevation = 24;
  rubik.camera.targetTilt = 0;
  rubik.camera.spin = 5;
  rubik = selectPaint(rubik, rubik.paintColor);
  rubik = editChanged(rubik);
end
%=============================================================================
function rubik = leaveEditor(rubik)
  if ~rubik.editing
    return
  end
  rubik.editing = false;
  set([rubik.swatches, rubik.clearButton], 'Visible', 'off');
  set(rubik.buttons.edit, 'String', 'Edit');
  set(rubik.stageCounter, 'String', 'READY', 'Color', [0.62 0.70 0.86]);
  set(rubik.stageName, 'String', 'Your cube');
  set(rubik.moveCaption, 'Color', [0.55 0.61 0.73]);
  showColors(rubik);
end
%=============================================================================
function [rubik, painted] = pollEditor(rubik)
  % The buttons and the net store their clicks; consume them here.
  painted = 0;
  for c = 1:numel(rubik.swatches)
    if isequal(get(rubik.swatches(c), 'UserData'), true)
      set(rubik.swatches(c), 'UserData', false);
      rubik = selectPaint(rubik, c);
    end
  end
  if isequal(get(rubik.clearButton, 'UserData'), true)
    set(rubik.clearButton, 'UserData', false);
    if rubik.editing
      rubik.colors(~rubik.isCenter) = rubik.blank;
      rubik = editChanged(rubik);
    end
  end
  click = get(rubik.netAxes, 'UserData');
  if ~isempty(click)
    set(rubik.netAxes, 'UserData', []);
    if rubik.editing
      [rubik, painted] = paintAt(rubik, click);
    end
  end
end
%=============================================================================
function rubik = selectPaint(rubik, color)
  rubik.paintColor = color;
  for c = 1:numel(rubik.swatches)
    marker = '';
    if c == color
      marker = 'o';
    end
    set(rubik.swatches(c), 'String', marker);
  end
end
%=============================================================================
function [rubik, painted] = paintAt(rubik, click)
  % Left click paints the chosen colour, right click clears the sticker.
  painted = 0;
  k = find(rubik.model.netXY(:, 1) == floor(click(1)) & ...
    rubik.model.netXY(:, 2) == floor(click(2)));
  if isempty(k) || rubik.isCenter(k)
    return
  end
  painted = rubik.paintColor;
  if click(3)
    painted = rubik.blank;
  end
  rubik.colors(k) = painted;
  rubik = editChanged(rubik);
end
%=============================================================================
function rubik = editChanged(rubik)
  % Show the painted cube and tell at once whether it can be solved.
  showColors(rubik);
  painted = nnz(rubik.colors(~rubik.isCenter) ~= rubik.blank);
  set(rubik.moveCount, 'String', sprintf('%d / 48', painted));
  counts = accumarray(rubik.colors(:), 1, [7 1]);
  tooMany = find(counts(1:6) > 9, 1);
  bad = [1.00 0.45 0.45];
  if ~isempty(tooMany)
    message = sprintf('more than 9 %s stickers', rubik.colorNames{tooMany});
    color = bad;
  elseif painted < 48
    message = 'stickers painted';
    color = [0.55 0.61 0.73];
  else
    try
      rubiks_cube_solve(rubik.model, rubik.colors);
      message = 'stickers painted - ready, press Solve';
      color = [0.40 0.90 0.55];
    catch err
      message = err.message;
      color = bad;
    end
  end
  set(rubik.moveCaption, 'String', message, 'Color', color);
end
%=============================================================================
function showColors(rubik)
  % Same colours on the cube and on the net: nothing is highlighted here.
  set([rubik.stickers, rubik.net], 'FaceVertexCData', rubik.palette(rubik.colors, :));
end
%=============================================================================
