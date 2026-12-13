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
skip_if_display_cannot_place_figures('native figure resize');
% Position names the bottom left corner of the drawing area. A script that gives a
% shown figure a new size leaves that corner where Position says, as the native
% window reports it, and Position reads back what the script set.
%=============================================================================
close all
% menu bar and toolbar above the drawing area
opened = [220 130 420 280];
f = figure('Name', 'script resize with bars', 'Position', opened);
assert_native_near(f, opened);
% smaller, then larger, in place
assert_resized(f, [220 130 380 260]);
assert_resized(f, [220 130 520 340]);
% one pixel wider: less than the window is resized for
assert_resized(f, [220 130 521 340]);
% the width alone, then the height alone
assert_resized(f, [220 130 440 340]);
assert_resized(f, [220 130 440 250]);
% moved and resized by the same statement
assert_resized(f, [180 170 380 260]);
close(f);
%=============================================================================
% no bar above the drawing area
opened = [200 120 400 300];
f = figure('Name', 'script resize without bars', 'MenuBar', 'none', 'ToolBar', 'none', ...
  'Position', opened);
assert_native_near(f, opened);
assert_resized(f, [200 120 360 240]);
assert_resized(f, [260 150 400 300]);
close(f);
%=============================================================================
fig = uifigure('Name', 'script resize uifigure', 'Position', opened);
assert_native_near(fig, opened);
assert_resized(fig, [260 150 360 240]);
assert_resized(fig, [260 150 420 320]);
close(fig);
%=============================================================================
function assert_resized(f, expected)
  f.Position = expected;
  asserts.isequal(f.Position, expected);
  assert_native_near(f, expected);
  % a report of the window that comes late must not write its own measure back
  for k = 1:20
    drawnow();
    pause(0.05);
  end
  native = nelson.graphics.internal.figureNativeGeometry(f);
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
