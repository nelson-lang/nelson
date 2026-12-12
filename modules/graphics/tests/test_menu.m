%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% menu: the dialog box answers the index of the button pressed, presses injected by a timer.
t = menu_answer(2);
choice = menu('Choose a color', 'Red', 'Green', 'Blue');
delete(t);
assert_isequal(choice, 2);
assert_isequal(class(choice), 'double');
assert_isequal(numel(findall(groot, 'Type', 'figure', 'Name', 'MENU')), 0);
% options as a cell array or a string array
t = menu_answer(1);
assert_isequal(menu('Pick', {'one', 'two'}), 1);
delete(t);
t = menu_answer(2);
assert_isequal(menu("Strings", ["s1", "s2"]), 2);
delete(t);
% closing the dialog box answers 0
t = menu_answer('close');
assert_isequal(menu('Close me', 'a', 'b'), 0);
delete(t);
assert_isequal(numel(findall(groot, 'Type', 'figure', 'Name', 'MENU')), 0);
%=============================================================================
% layout: message on top, one button per option under it, first option first
t = menu_answer('inspect');
menu('Choose a color', 'Red', 'Green', 'Blue');
delete(t);
layout = getappdata(groot, 'menu_test_layout');
rmappdata(groot, 'menu_test_layout');
assert_isequal(layout.Name, 'MENU');
assert_isequal(layout.Resize, 'off');
assert_isequal(layout.MenuBar, 'none');
assert_isequal(layout.NumberTitle, 'off');
assert_isequal(layout.strings, {'Red', 'Green', 'Blue', 'Choose a color'});
buttons = layout.positions(1:3, :);
label = layout.positions(4, :);
% 10 pixels around, 5 between the buttons, all the buttons as wide as the widest label
assert_isequal(buttons(:, 1), [10; 10; 10]);
assert_isequal(buttons(3, 2), 10);
assert_isapprox(diff(buttons(:, 2)), -(buttons(1, 4) + 5) * [1; 1], 1e-9);
assert_isequal(buttons(:, 3), buttons(1, 3) * [1; 1; 1]);
assert_isapprox(buttons(1, 3), max(layout.extents(1:3, 3)) + 22, 1e-9);
assert_isapprox(buttons(1, 4), layout.extents(1, 4) + 12, 1e-9);
% the message at least 120 pixels wide, above the first button
assert_isequal(label(3), 120);
assert_isapprox(label(2), buttons(1, 2) + buttons(1, 4) + 5, 1e-9);
assert_isapprox(layout.Position(3:4), [140, label(2) + label(4) + 10], 1e-9);
screen = get(groot, 'ScreenSize');
assert_isapprox(layout.Position(1:2), [30, screen(4) - 60 - layout.Position(4)], 1e-9);
%=============================================================================
% nothing to choose from: no dialog box, 0
assert_isequal(menu('Nothing'), 0);
assert_isequal(menu('Nothing', {}), 0);
r = evalc('menu(''Nothing'');');
assert_istrue(contains(r, 'no options to choose from'));
%=============================================================================
msg = 'Message must be a character vector or a string scalar.';
assert_checkerror('menu(1, ''a'')', msg, 'Nelson:menu:invalidMessage');
msg = 'Options must be character vectors, string scalars, a cell array of character vectors or a string array.';
assert_checkerror('menu(''t'', 1, 2)', msg, 'Nelson:menu:invalidOption');
assert_checkerror('menu(''t'', ''a'', [''ab''; ''cd''])', msg, 'Nelson:menu:invalidOption');
%=============================================================================
function t = menu_answer(answer)
  t = timer('ExecutionMode', 'fixedSpacing', 'Period', 0.1, 'StartDelay', 0.2, ...
    'TasksToExecute', 100, 'TimerFcn', @(src, ~) menu_step(answer, src));
  start(t);
end
%=============================================================================
function menu_step(answer, t)
  f = findall(groot, 'Type', 'figure', 'Name', 'MENU');
  if isempty(f) || strcmp(f(1).Visible, 'off')
    return
  end
  f = f(1);
  stop(t);
  if ischar(answer) && strcmp(answer, 'close')
    close(f);
    return
  end
  controls = findall(f, 'Type', 'uicontrol');
  buttons = findall(f, 'Style', 'pushbutton');
  [~, order] = sort(arrayfun(@(b) -b.Position(2), buttons));
  buttons = buttons(order);
  if ischar(answer)
    [~, order] = sort(arrayfun(@(c) c.Position(2), controls));
    controls = controls(order([3 2 1 4]));
    layout = struct('Name', f.Name, 'Resize', char(f.Resize), 'MenuBar', char(f.MenuBar), ...
      'NumberTitle', char(f.NumberTitle), 'Position', f.Position);
    layout.strings = arrayfun(@(c) char(c.String), controls, 'UniformOutput', false)';
    layout.positions = cell2mat(arrayfun(@(c) c.Position, controls, 'UniformOutput', false));
    layout.extents = cell2mat(arrayfun(@(c) c.Extent, controls, 'UniformOutput', false));
    setappdata(groot, 'menu_test_layout', layout);
    close(f);
    return
  end
  % the action a press in the window sends
  nelson.graphics.internal.webUicontrolAction(buttons(answer), 1);
end
%=============================================================================
