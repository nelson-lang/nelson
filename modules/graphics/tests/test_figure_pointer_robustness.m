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
% Robustness of the pointer events: entering and leaving the figure, a gesture
% cancelled by a focus loss, callbacks deleting the objects of the gesture, an
% error inside a callback.
global ROBUST_SEEN
ROBUST_SEEN = {};
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Position', [0.1 0.1 0.8 0.8], 'XLim', [0 10], 'YLim', [0 100]);
h = line('Parent', ax, 'XData', [0 10], 'YData', [0 100], 'LineWidth', 4);
drawnow();
%=============================================================================
% enter and leave: internal state only, CurrentPoint kept, no callback
f.WindowButtonMotionFcn = @(src, evt) robust_record('motion');
__figure_mouse_event__(f, 'motion', [30 40], 'web');
__figure_mouse_event__(f, 'enter', [0 0], 'web');
assert_istrue(__figure_pointer_state__(f).Inside);
__figure_mouse_event__(f, 'leave', [500 500], 'web');
drawnow();
assert_isfalse(__figure_pointer_state__(f).Inside);
assert_isequal(f.CurrentPoint, [30 40]);
assert_isequal(ROBUST_SEEN, {'motion'});
f.WindowButtonMotionFcn = [];
%=============================================================================
% a cancelled gesture ends the drag without WindowButtonUpFcn
ROBUST_SEEN = {};
f.WindowButtonUpFcn = @(src, evt) robust_record('up');
__figure_mouse_event__(f, 'press', [200 150], 'web');
assert_isequal(__figure_pointer_state__(f).Button, 1);
__figure_mouse_event__(f, 'cancel', [0 0], 'web');
drawnow();
s = __figure_pointer_state__(f);
assert_isequal(s.Button, 0);
assert_istrue(isempty(s.CaptureObject));
assert_istrue(isempty(ROBUST_SEEN));
% a release outside the figure still runs WindowButtonUpFcn
__figure_mouse_event__(f, 'press', [200 150], 'web');
__figure_mouse_event__(f, 'release', [-50 900], 'web');
drawnow();
assert_isequal(ROBUST_SEEN, {'up'});
f.WindowButtonUpFcn = [];
%=============================================================================
% WindowButtonDownFcn deletes the object under the pointer: its ButtonDownFcn
% does not run
ROBUST_SEEN = {};
f.WindowButtonDownFcn = @(src, evt) delete(h);
h.ButtonDownFcn = @(src, evt) robust_record('line');
__figure_mouse_event__(f, 'press', [200 150], 'web');
__figure_mouse_event__(f, 'release', [200 150], 'web');
drawnow();
assert_isfalse(isvalid(h));
assert_istrue(isempty(ROBUST_SEEN));
%=============================================================================
% an error inside a callback does not stop the next ones
f.WindowButtonDownFcn = @(src, evt) error('robust:failure', 'failure inside a callback');
f.WindowButtonUpFcn = @(src, evt) robust_record('up');
__figure_mouse_event__(f, 'press', [20 20], 'web');
__figure_mouse_event__(f, 'release', [20 20], 'web');
drawnow();
assert_isequal(ROBUST_SEEN, {'up'});
assert_isequal(__figure_pointer_state__(f).Button, 0);
%=============================================================================
% WindowButtonDownFcn closes the figure: the axes ButtonDownFcn does not run
ROBUST_SEEN = {};
f.WindowButtonUpFcn = [];
f.WindowButtonDownFcn = @(src, evt) close(src);
ax.ButtonDownFcn = @(src, evt) robust_record('axes');
__figure_mouse_event__(f, 'press', [200 150], 'web');
drawnow();
assert_isfalse(isvalid(f));
assert_istrue(isempty(ROBUST_SEEN));
%=============================================================================
f = figure('Visible', 'off');
assert_checkerror('__figure_mouse_event__(f, ''drag'', [1 1])', ...
  _('Action must be ''press'', ''motion'', ''release'', ''scroll'', ''enter'', ''leave'' or ''cancel''.'));
close(f);
%=============================================================================
function robust_record(name)
  global ROBUST_SEEN
  ROBUST_SEEN{end + 1} = name;
end
%=============================================================================
