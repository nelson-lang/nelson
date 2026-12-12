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
% The wheel runs WindowScrollWheelFcn with the notches turned (positive down)
% and the lines a notch scrolls; CurrentPoint follows the pointer.
global SCROLL_SEEN
SCROLL_SEEN = {};
f = figure('Visible', 'off');
axes(f);
f.WindowScrollWheelFcn = @(src, evt) record_scroll(src, evt);
assert_istrue(nelson.graphics.internal.figureMouseEvent(f, 'scroll', [30 40], 'web', struct('VerticalScrollCount', 2)));
drawnow();
assert_isequal(numel(SCROLL_SEEN), 1);
evt = SCROLL_SEEN{1};
assert_isequal(evt.VerticalScrollCount, 2);
assert_isequal(evt.VerticalScrollAmount, 3);
assert_isequal(fieldnames(evt), ...
  {'VerticalScrollCount'; 'VerticalScrollAmount'; 'Source'; 'EventName'});
assert_isequal(evt.EventName, 'WindowScrollWheel');
assert_isequal(evt.Source, f);
assert_isequal(f.CurrentPoint, [30 40]);
nelson.graphics.internal.figureMouseEvent(f, 'scroll', [30 40], 'native', struct('VerticalScrollCount', -1, ...
  'HorizontalScrollCount', 1));
drawnow();
assert_isequal(SCROLL_SEEN{2}.VerticalScrollCount, -1);
% the horizontal wheel stays in the pointer state
assert_isequal(nelson.graphics.internal.figurePointerState(f).WheelCount, [-1 1]);
% without the callback the wheel is not delivered
f.WindowScrollWheelFcn = '';
assert_isfalse(nelson.graphics.internal.figureMouseEvent(f, 'scroll', [30 40], 'web', struct('VerticalScrollCount', ...
  1)));
close(f);
clear global SCROLL_SEEN
%=============================================================================
% the gesture as a struct: button, modifiers and click count give SelectionType
f = figure('Visible', 'off');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('Button', 3));
assert_isequal(f.SelectionType, 'alt');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('Button', 2));
assert_isequal(f.SelectionType, 'extend');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('Modifiers', {{'shift'}}));
assert_isequal(f.SelectionType, 'extend');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('Modifiers', {{'control'}}));
assert_isequal(f.SelectionType, 'alt');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('ClickCount', 2));
assert_isequal(f.SelectionType, 'open');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct());
assert_isequal(f.SelectionType, 'normal');
assert_checkerror(['nelson.graphics.internal.figureMouseEvent(', ...
  'f, ''press'', [30 40], ''web'', struct(''Button'', 4))'], ...
  _('Button must be 1, 2 or 3.'));
assert_checkerror(['nelson.graphics.internal.figureMouseEvent(', ...
  'f, ''press'', [30 40], ''web'', struct(''Modifiers'', {{''hyper''}}))'], ...
  _('Modifiers must be ''shift'', ''control'', ''alt'' or ''command''.'));
assert_checkerror('nelson.graphics.internal.figureMouseEvent(f, ''press'', [30 40], ''web'', 3)', ...
  _('Pointer gesture must be a SelectionType or a scalar struct.'));
% the buttons held: right alone is alt, left and right together are the middle button
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('Buttons', 2));
assert_isequal(f.SelectionType, 'alt');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('Buttons', 3));
assert_isequal(f.SelectionType, 'extend');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('Buttons', 4));
assert_isequal(f.SelectionType, 'extend');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('Buttons', 1));
assert_isequal(f.SelectionType, 'normal');
assert_checkerror(['nelson.graphics.internal.figureMouseEvent(', ...
  'f, ''press'', [30 40], ''web'', struct(''Buttons'', 8))'], ...
  _('Buttons must be an integer from 0 to 7.'));
% the pointer: a finger presses like the left button, a pen has its three buttons
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('PointerType', 'touch'));
assert_isequal(f.SelectionType, 'normal');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'web', struct('PointerType', "pen", 'Button', 3));
assert_isequal(f.SelectionType, 'alt');
nelson.graphics.internal.figureMouseEvent(f, 'press', [30 40], 'native', struct('PointerType', 'mouse', ...
  'ClickCount', 2));
assert_isequal(f.SelectionType, 'open');
assert_checkerror(['nelson.graphics.internal.figureMouseEvent(', ...
  'f, ''press'', [30 40], ''web'', struct(''PointerType'', ''stylus''))'], ...
  _('PointerType must be ''mouse'', ''touch'' or ''pen''.'));
touchRight = 'struct(''PointerType'', ''touch'', ''Button'', 3)';
assert_checkerror(['nelson.graphics.internal.figureMouseEvent(f, ''press'', [30 40], ''web'', ', touchRight, ')'], ...
  _('A touch has button 1 only.'));
close(f);
%=============================================================================
function record_scroll(~, evt)
  global SCROLL_SEEN
  SCROLL_SEEN{end + 1} = evt;
end
%=============================================================================
