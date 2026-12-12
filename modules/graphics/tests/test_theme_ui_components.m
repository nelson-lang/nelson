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
% UI components follow the figure theme, inside containers too; colors the user set are kept.
%=============================================================================
surfaceLight = [245 245 245] / 255;
surfaceDark = [33 33 33] / 255;
inputLight = [1 1 1];
inputDark = [18 18 18] / 255;
inkLight = [33 33 33] / 255;
inkDark = [217 217 217] / 255;
tol = 1e-6;
%=============================================================================
for created = {'light', 'dark'}
  f = figure('Visible', 'off', 'Theme', created{1});
  tg = uitabgroup(f, 'Position', [0 0.5 1 0.5]);
  t1 = uitab(tg, 'Title', 'A');
  t2 = uitab(tg, 'Title', 'B', 'BackgroundColor', [0.2 0 0], 'ForegroundColor', [1 1 0]);
  tb = uitable(t1, 'Data', magic(3));
  p = uipanel(f, 'Position', [0 0 0.5 0.5]);
  pb = uicontrol(p, 'Style', 'pushbutton', 'String', 'Go');
  pm = uicontrol(p, 'Style', 'popupmenu', 'String', {'a', 'b'});
  ed = uicontrol(p, 'Style', 'edit');
  lb = uicontrol(p, 'Style', 'listbox', 'String', {'a'});
  tx = uicontrol(p, 'Style', 'text', 'String', 't');
  explicitPush = uicontrol(f, 'Style', 'pushbutton', 'BackgroundColor', [0 0.5 0]);
  ax = axes(p, 'Position', [0.5 0.5 0.4 0.4]);
  for name = {created{1}, 'dark', 'light'}
    set(f, 'Theme', name{1});
    dark = strcmp(name{1}, 'dark');
    surface = surfaceLight; input = inputLight; ink = inkLight;
    rows = [1 1 1; surfaceLight];
    if dark
      surface = surfaceDark; input = inputDark; ink = inkDark;
      rows = [inputDark; surfaceDark];
    end
    for h = [t1, p, pb, tx]
      assert_isapprox(h.BackgroundColor, surface, tol);
      assert_isapprox(h.ForegroundColor, ink, tol);
    end
    for h = [pm, ed, lb]
      assert_isapprox(h.BackgroundColor, input, tol);
      assert_isapprox(h.ForegroundColor, ink, tol);
    end
    assert_isapprox(tb.BackgroundColor, rows, tol);
    assert_isapprox(tb.ForegroundColor, ink, tol);
    % colors set by the user stay
    assert_isapprox(t2.BackgroundColor, [0.2 0 0], tol);
    assert_isapprox(t2.ForegroundColor, [1 1 0], tol);
    assert_isapprox(explicitPush.BackgroundColor, [0 0.5 0], tol);
    assert_isapprox(explicitPush.ForegroundColor, ink, tol);
    % panel borders do not change with the theme
    assert_isapprox(p.BorderColor, [125 125 125] / 255, tol);
    % an axes inside a panel follows the theme too
    if dark
      assert_isapprox(ax.Color, inputDark, tol);
      assert_isapprox(ax.XColor, inkDark, tol);
    else
      assert_isapprox(ax.Color, [1 1 1], tol);
      assert_isapprox(ax.XColor, inkLight, tol);
    end
  end
  close(f);
end
%=============================================================================
% a color the user set equal to the default value is kept as well
f = figure('Visible', 'off');
u1 = uicontrol(f, 'Style', 'pushbutton', 'BackgroundColor', surfaceLight);
u2 = uicontrol(f, 'Style', 'text');
set(u2, 'BackgroundColor', [1 1 1]);
u3 = uicontrol(f, 'Style', 'text');
u3.ForegroundColor = inkLight;
t = uitable(f, 'BackgroundColor', [1 1 1; surfaceLight]);
theme(f, 'dark');
assert_isapprox(u1.BackgroundColor, surfaceLight, tol);
assert_isapprox(u1.ForegroundColor, inkDark, tol);
assert_isapprox(u2.BackgroundColor, [1 1 1], tol);
assert_isapprox(u3.ForegroundColor, inkLight, tol);
assert_isapprox(u3.BackgroundColor, surfaceDark, tol);
assert_isapprox(t.BackgroundColor, [1 1 1; surfaceLight], tol);
close(f);
%=============================================================================
% the background follows a change of Style
f = figure('Visible', 'off', 'Theme', 'dark');
u = uicontrol(f, 'Style', 'popupmenu', 'String', {'a'});
assert_isapprox(u.BackgroundColor, inputDark, tol);
u.Style = 'pushbutton';
assert_isapprox(u.BackgroundColor, surfaceDark, tol);
u.Style = 'edit';
assert_isapprox(u.BackgroundColor, inputDark, tol);
close(f);
%=============================================================================
% titles and labels of an axes follow the theme; plot keeps the axes background of the theme
f = figure('Visible', 'off', 'Theme', 'dark');
tg = uitabgroup(f);
ax = axes(uitab(tg));
plot(ax, 1:3);
title(ax, 'T', 'S');
ax2 = axes(f);
title(ax2, 'R', 'Color', [1 0 0]);
assert_isapprox(ax.Color, inputDark, tol);
for h = [ax.Title, ax.Subtitle, ax.XLabel, ax.YLabel]
  assert_isapprox(h.Color, inkDark, tol);
end
theme(f, 'light');
assert_isapprox(ax.Color, [1 1 1], tol);
for h = [ax.Title, ax.Subtitle, ax.XLabel, ax.YLabel]
  assert_isapprox(h.Color, inkLight, tol);
end
assert_isapprox(ax2.Title.Color, [1 0 0], tol);
close(f);
%=============================================================================
% the web description carries the theme colors of the tab bar and table headers
f = figure('Visible', 'off', 'Theme', 'dark');
tg = uitabgroup(f);
uitab(tg, 'Title', 'A');
uitab(tg, 'Title', 'B', 'ForegroundColor', [1 1 0]);
uitable(f, 'Data', magic(2), 'Position', [10 10 200 100]);
drawnow();
live = nelson.graphics.internal.webDisplayList(f);
assert_istrue(contains(live, '"barColor":"rgb(51,51,51)"'));
assert_istrue(contains(live, '"tabColors":["rgb(217,217,217)","rgb(255,255,0)"]'));
assert_istrue(contains(live, '"headerColor":"rgb(33,33,33)"'));
assert_istrue(contains(live, '"headerTextColor":"rgb(217,217,217)"'));
assert_istrue(contains(live, '"emptyColor":"rgb(18,18,18)"'));
assert_istrue(contains(live, '"theme":"dark"'));
close(f);
%=============================================================================
