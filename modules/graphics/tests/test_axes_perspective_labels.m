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
% In 3-D the x and y labels stay level and the z label reads upwards, in both
% projections. In perspective the title sits above the box drawn and the z label beside
% the outer end of its leaning ruler.
set(groot, 'DefaultFigurePosition', [338 144 859 517]);
f = figure('Visible', 'off');
views = [-37.5 30; 30 50; 120 20; -60 10; 45 30];
for proj = {'orthographic', 'perspective'}
  for k = 1:size(views, 1)
    clf(f);
    ax = axes(f);
    surf(ax, peaks(20));
    camproj(ax, proj{1});
    view(ax, views(k, :));
    hx = xlabel(ax, 'x');
    hy = ylabel(ax, 'y');
    hz = zlabel(ax, 'zlabel');
    drawnow();
    asserts.isequal(hx.Rotation, 0);
    asserts.isequal(hy.Rotation, 0);
    asserts.isequal(hz.Rotation, 90);
    asserts.isequal(hz.HorizontalAlignment, 'center');
    asserts.isequal(hz.VerticalAlignment, 'bottom');
  end
end
%=============================================================================
% the labels are read back where they are drawn: in perspective pixels and normalized
% units count from the box drawn, which does not fill the Position box
expectedX = [411.692 -1.822; 296.768 -0.638; 511.389 0.345; 503.988 -8.370; 212.49 2.4905];
expectedY = [176.384 4.441; 538.052 16.482; 276.027 -9.613; 268.233 -15.039; 445.624 2.4905];
expectedZ = [-29.52 226.451; -33.872 179.861; -29.901 196.156; -30.446 202.728; -28.488 214.708];
expectedText = [304.013 237.442; 182.385 225.416; 287.281 324.846; 364.367 295.074; 166.837 282.171];
expectedNormalized = [0.4615 0.5848; 0.2623 0.5365; 0.4461 0.8110; 0.5799 0.7458; 0.2528 0.6958];
for k = 1:size(views, 1)
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  camproj(ax, 'perspective');
  view(ax, views(k, :));
  h = [xlabel(ax, 'x'), ylabel(ax, 'y'), zlabel(ax, 'zlabel'), text(ax, 5, 5, 5, 'q')];
  drawnow();
  set(h, 'Units', 'pixels');
  P = reshape([h.Position], 3, [])';
  asserts.istrue(all(abs(P(1, 1:2) - expectedX(k, :)) < 0.5));
  asserts.istrue(all(abs(P(2, 1:2) - expectedY(k, :)) < 0.5));
  asserts.istrue(all(abs(P(3, 1:2) - expectedZ(k, :)) < 0.5));
  asserts.istrue(all(abs(P(4, 1:2) - expectedText(k, :)) < 0.5));
  h(4).Units = 'normalized';
  asserts.istrue(all(abs(h(4).Position(1:2) - expectedNormalized(k, :)) < 1e-3));
end
%=============================================================================
% so do the texts of any 3-D view whose box does not fill the Position box
cases = {'zoomout', 'zoomin', 'equal', 'pbaspect', 'vis3d'};
expectedText = [117.895 139.62; 252.696 338.784; 205.174 210.78; 176.943 237.121; 73.4915 215.915];
expectedTitle = [126.133 283.46; 270.432 606.014; 222.02 424.75; 189.341 424.75; 173.168 436.279];
expectedNormalized = [0.46709 0.49558; 0.46709 0.56086; 0.46189 0.49829; 0.46709 0.56086; 0.21053 0.49688];
for k = 1:numel(cases)
  clf(f);
  ax = axes(f);
  surf(ax, peaks(20));
  view(ax, -37.5, 30);
  drawnow();
  switch cases{k}
    case 'zoomout'
      ax.CameraViewAngle = ax.CameraViewAngle * 1.5;
    case 'zoomin'
      ax.CameraViewAngle = ax.CameraViewAngle * 0.7;
    case 'equal'
      axis(ax, 'equal');
    case 'pbaspect'
      pbaspect(ax, [1 1 1]);
    case 'vis3d'
      axis(ax, 'vis3d');
      view(ax, 20, 60);
  end
  h = [text(ax, 5, 5, 5, 'q'), title(ax, 'T')];
  drawnow();
  set(h, 'Units', 'pixels');
  asserts.istrue(all(abs(h(1).Position(1:2) - expectedText(k, :)) < 0.5));
  asserts.istrue(all(abs(h(2).Position(1:2) - expectedTitle(k, :)) < 0.6));
  h(1).Units = 'normalized';
  asserts.istrue(all(abs(h(1).Position(1:2) - expectedNormalized(k, :)) < 1e-3));
end
%=============================================================================
% and so do those of a 2-D view whose fixed aspect shrinks the box
positions = {[0.2 0.2 0.3 0.6], [0.1 0.3 0.8 0.3], []};
expectedText = [61.9604 82.6475; 58.8637 78.5; 127.3 211.5];
expectedTitle = [130 166.908; 123.447 158.475; 211.5 424.75];
expectedNormalized = [0.23628 0.5 0.5 1.016; 0.23628 0.5 0.5 1.016; 0.3 0.5 0.5 1.0065];
for k = 1:numel(positions)
  clf(f);
  ax = axes(f);
  plot(ax, [3 12], [2 8]);
  if isempty(positions{k})
    pbaspect(ax, [1 1 1]);
  else
    axis(ax, 'equal');
    ax.Position = positions{k};
  end
  h = [text(ax, 5, 5, 0, 'q'), title(ax, 'T')];
  drawnow();
  set(h, 'Units', 'pixels');
  asserts.istrue(all(abs(h(1).Position(1:2) - expectedText(k, :)) < 0.5));
  asserts.istrue(all(abs(h(2).Position(1:2) - expectedTitle(k, :)) < 0.5));
  set(h, 'Units', 'normalized');
  asserts.istrue(all(abs([h(1).Position(1:2), h(2).Position(1:2)] - expectedNormalized(k, :)) < 1e-3));
end
%=============================================================================
% in data units the x and y labels hang a quarter of the ruler drawn from its lower end
clf(f);
ax = axes(f);
surf(ax, peaks(20));
camproj(ax, 'perspective');
view(ax, -37.5, 30);
hx = xlabel(ax, 'x');
hy = ylabel(ax, 'y');
drawnow();
asserts.isapprox(hx.Position, [6.89471 -0.153021 -10.5281], 1e-3);
asserts.isapprox(hy.Position, [-0.37596 7.26597 -10.8859], 1e-3);
%=============================================================================
% and drawn beside the outer end of the leaning ruler, upright
clf(f);
ax = axes(f);
surf(ax, peaks(20));
camproj(ax, 'perspective');
view(ax, -37.5, 30);
xlabel(ax, 'the x label');
zlabel(ax, 'the z label');
drawnow();
d = jsondecode(nelson.graphics.internal.webDisplayList(f));
primitives = d.primitives;
if isstruct(primitives)
  primitives = num2cell(primitives);
end
drawn = struct();
for k = 1:numel(primitives)
  q = primitives{k};
  if isfield(q, 'text') && any(strcmp(q.text, {'the x label', 'the z label'}))
    drawn.(strrep(q.text, ' ', '_')) = q;
  end
end
asserts.isequal(drawn.the_x_label.rotation, 0);
asserts.isequal(drawn.the_z_label.rotation, 90);
asserts.istrue(drawn.the_z_label.x > 84 && drawn.the_z_label.x < 87);
asserts.istrue(abs(drawn.the_z_label.y - 234.5) < 1);
%=============================================================================
% the title of a perspective view is read back where it is drawn, above the box drawn
sizes = [859 517; 900 350];
titleViews = [-37.5 30; 30 50; 120 20; 0 10];
orthographic = {[14.83 16.3 11], [3.445 21.35 10.82], [5.778 7.563 10.71], [10 12.04 9.246];
                [14.86 16.34 13.14], [3.405 21.42 10.87], [5.752 7.548 12.84], [10 12.05 9.303]};
perspective = {[13.81 14.75 11.15], [3.872 20.21 11.66], [7.407 8.18 10.51], [10 11.18 8.912];
               [13.84 14.79 13.29], [3.832 20.28 11.71], [7.38 8.164 12.63], [10 11.19 8.971]};
for s = 1:size(sizes, 1)
  for k = 1:size(titleViews, 1)
    f.Position = [100 100 sizes(s, :)];
    clf(f);
    ax = axes(f);
    surf(ax, peaks(20));
    view(ax, titleViews(k, :));
    t = title(ax, 'title');
    drawnow();
    asserts.isapprox(t.Position, orthographic{s, k}, 1e-3);
    camproj(ax, 'perspective');
    drawnow();
    asserts.isapprox(t.Position, perspective{s, k}, 1e-3);
  end
end
close(f);
%=============================================================================
% in both projections the title of a 3-D view sits above the box as drawn: it follows
% the box when the view angle, the target or the camera position moves it
cases = {'auto', 'camva8', 'camva12', 'target', 'pan'};
figureSizes = [859 517; 500 700];
expected = {[14.832 16.297 10.999], [14.818 16.279 10.967], [14.842 16.311 13.09], ...
            [14.874 16.438 10.983], [14.832 16.297 10.999];
            [14.816 16.276 10.962], [14.822 16.284 10.976], [14.848 16.319 13.104], ...
            [14.858 16.416 10.946], [14.816 16.276 10.962]};
f = figure('Visible', 'off');
for s = 1:size(figureSizes, 1)
  for c = 1:numel(cases)
    f.Position = [100 100 figureSizes(s, :)];
    clf(f);
    ax = axes(f);
    surf(ax, peaks(20));
    view(ax, -37.5, 30);
    switch cases{c}
      case 'camva8'
        camva(ax, 8);
      case 'camva12'
        camva(ax, 12);
      case 'target'
        camtarget(ax, [5 5 2]);
      case 'pan'
        campos(ax, ax.CameraPosition + [3 -2 1]);
        camtarget(ax, ax.CameraTarget + [3 -2 1]);
    end
    t = title(ax, 'title');
    drawnow();
    asserts.isapprox(t.Position, expected{s, c}, 1e-3);
  end
end
%=============================================================================
% zoomed in, the box pushes the title out of the frame
f.Position = [100 100 859 517];
clf(f);
ax = axes(f);
surf(ax, peaks(20));
view(ax, -37.5, 30);
camva(ax, 8);
title(ax, 'the title');
drawnow();
d = jsondecode(nelson.graphics.internal.webDisplayList(f));
primitives = d.primitives;
if isstruct(primitives)
  primitives = num2cell(primitives);
end
found = false;
for k = 1:numel(primitives)
  q = primitives{k};
  if isfield(q, 'text') && strcmp(q.text, 'the title')
    found = true;
    asserts.istrue(q.y < 0);
  end
end
asserts.istrue(found);
close(f);
%=============================================================================
% logarithmic and reversed axes: the box drawn and the title read back follow the scales
[x, y, z] = peaks(18);
zLimits = [1 1000; 1 1e4; 10 1e5; 0.01 10; 1 100];
expectedLog = [3650.02 56198.7 561987 36.5002 237.063];
expectedLinear = [1187.24 11874.1 118741 11.8724 118.556];
f = figure('Visible', 'off', 'Position', [100 100 859 517]);
for k = 1:size(zLimits, 1)
  clf(f);
  ax = axes(f);
  surf(ax, 10.^((x + 3) / 3), 10.^((y + 3) / 3), 10.^((z + 7) / 7));
  t = title(ax, 'T');
  set(ax, 'XScale', 'log', 'YScale', 'log', 'ZScale', 'log');
  zlim(ax, zLimits(k, :));
  drawnow();
  asserts.isapprox(t.Position, [30.4244 42.6329 expectedLog(k)], 1e-4);
  set(ax, 'ZScale', 'linear');
  drawnow();
  asserts.isapprox(t.Position, [30.4244 42.6329 expectedLinear(k)], 1e-4);
end
for proj = {'orthographic', 'perspective'}
  clf(f);
  ax = axes(f);
  surf(ax, 10.^((x + 3) / 3), 10.^((y + 3) / 3), 10.^((z + 7) / 7));
  t = title(ax, 'T');
  set(ax, 'XScale', 'log', 'YScale', 'log', 'ZScale', 'log', 'XDir', 'reverse', 'ZDir', 'reverse');
  camproj(ax, proj{1});
  drawnow();
  if strcmp(proj{1}, 'orthographic')
    asserts.isapprox(t.Position(1:2), [3.2868 42.633], 1e-4);
  else
    asserts.isapprox(t.Position(1:2), [4.1555 29.833], 1e-4);
  end
  asserts.istrue(all(isfinite(t.Position)));
  asserts.istrue(all(ax.TightInset < 0.1));
end
close(f);
%=============================================================================
