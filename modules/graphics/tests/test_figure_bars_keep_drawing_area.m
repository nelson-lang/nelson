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
skip_if_portable_graphics_backend('native figure window placement is not available.');
skip_if_display_cannot_place_figures('native figure placement', 10);
% The menu bar and the toolbar sit above the drawing area. When one of them appears
% or goes, the window grows or shrinks on that side: the drawing area stays where
% Position says, as the native window reports it.
%=============================================================================
close all
requested = [240 160 400 280];
f = figure('Name', 'bars keep the drawing area', 'Position', requested);
assert_native_near(f, requested);
% both bars go: ToolBar 'auto' follows MenuBar
f.MenuBar = 'none';
assert_native_stays(f, requested);
% the toolbar alone
f.ToolBar = 'figure';
assert_native_stays(f, requested);
% the menu bar comes back above the toolbar
f.MenuBar = 'figure';
assert_native_stays(f, requested);
% the menu bar alone
f.ToolBar = 'none';
assert_native_stays(f, requested);
close(f);
%=============================================================================
% a window that opens without any bar sits at its Position too
f = figure('Name', 'no bar at all', 'MenuBar', 'none', 'Position', requested);
assert_native_near(f, requested);
f.MenuBar = 'figure';
assert_native_stays(f, requested);
close(f);
%=============================================================================
function assert_native_stays(f, expected)
  % the window needs a few event-loop turns to take the change and report its place
  for k = 1:30
    drawnow();
    pause(0.05);
  end
  native = nelson.graphics.internal.figureNativeGeometry(f);
  asserts.isfalse(isempty(native), 'no native figure window');
  % macOS window manager can round the content-area height by up to 4 px
  asserts.istrue(all(abs(native - expected) <= 4), ...
    sprintf('drawing area on screen [%s] expected to stay near [%s]', num2str(native), ...
    num2str(expected)));
  asserts.isequal(f.Position, expected);
  asserts.isequal(f.InnerPosition, expected);
  asserts.isequal(f.OuterPosition, expected);
end
%=============================================================================
function assert_native_near(f, expected)
  tolerance = 4;
  % the native window settles a moment after drawnow, longer when its page loads cold
  native = [];
  for k = 1:200
    drawnow();
    native = nelson.graphics.internal.figureNativeGeometry(f);
    if ~isempty(native) && all(abs(native - expected) <= tolerance)
      break
    end
    pause(0.05);
  end
  asserts.isfalse(isempty(native), 'no native figure window');
  asserts.istrue(all(abs(native - expected) <= tolerance), ...
    sprintf('drawing area on screen [%s] expected near [%s]', num2str(native), num2str(expected)));
end
%=============================================================================
