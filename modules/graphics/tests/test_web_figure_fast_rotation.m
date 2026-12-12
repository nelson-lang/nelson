%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Reproduces the native-desktop rotation gesture protocol: the first and last
% frames carry a historyGroup and go through the nelson.graphics.internal.webFigureAction macro
% (history + state), while the intermediate frames take the lean C++ fast path
% (nelson.graphics.internal.webDisplayList / nlsWebGuiSetAxesView) with no history. The two paths
% must set the axes View identically, and a single undo must restore the
% pre-gesture view (the whole gesture coalesces into one history entry).
%=============================================================================
f = figure('Visible', 'off');
surf(peaks(30));
axis('off');
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
ax = gca();
axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
view(ax, -37.5, 30);
drawnow();
before = ax.View;

group = 'rotation-gesture';

% First frame of the gesture: macro path, records the pre-drag view for undo.
first = struct('action', 'view', 'axesHandle', axesHandle, ...
  'azimuth', -30, 'elevation', 32, 'historyGroup', group);
nelson.graphics.internal.webFigureAction(handle, jsonencode(first), false);
asserts.isequal(ax.View, [-30 32]);

% Intermediate frames: C++ fast path, same function the macro uses, no history.
nelson.graphics.internal.webDisplayList(f, ax, -20, 36, false);
nelson.graphics.internal.webDisplayList(f, ax, -5, 44, false);
asserts.isequal(ax.View, [-5 44]);

% Final frame on release: macro path again, same group, coalesces the gesture.
last = struct('action', 'view', 'axesHandle', axesHandle, ...
  'azimuth', 12, 'elevation', 50, 'historyGroup', group);
reply = jsondecode(nelson.graphics.internal.webFigureAction(handle, jsonencode(last), false));
asserts.isequal(ax.View, [12 50]);
asserts.istrue(reply.state.canUndo);

% One undo returns to the pre-gesture view: the intermediate fast-path frames
% added no stray history entries, so the gesture is a single undoable step.
nelson.graphics.internal.webFigureAction(handle, '{"action":"undo"}');
asserts.isapprox(ax.View, before, 1e-10);

% Redo restores the final view of the gesture.
nelson.graphics.internal.webFigureAction(handle, '{"action":"redo"}');
asserts.isequal(ax.View, [12 50]);

close(f);
%=============================================================================
