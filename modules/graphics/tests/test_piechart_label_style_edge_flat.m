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
% piechart / donutchart LabelStyle 'name', 'namedata', 'namepercent' and
% EdgeColor 'flat'; bubblecloud EdgeColor 'flat'.
%=============================================================================
for ctor = {@piechart, @donutchart}
  f = figure('Visible', 'off');
  p = ctor{1}(f, [1 2 3], ["apple" "bean" "corn"]);
  % names given: the automatic style is 'namepercent'
  assert_isequal(p.LabelStyle, 'namepercent');
  assert_isequal(p.LabelStyleMode, 'auto');
  assert_isequal(cellstr(p.Labels), {'apple (16.7%)', 'bean (33.3%)', 'corn (50%)'});
  p.LabelStyle = 'name';
  assert_isequal(p.LabelStyleMode, 'manual');
  assert_isequal(cellstr(p.Labels), {'apple', 'bean', 'corn'});
  p.LabelStyle = 'namedata';
  assert_isequal(cellstr(p.Labels), {'apple (1)', 'bean (2)', 'corn (3)'});
  p.LabelStyle = 'namepercent';
  assert_isequal(cellstr(p.Labels), {'apple (16.7%)', 'bean (33.3%)', 'corn (50%)'});
  p.LabelStyle = 'data';
  assert_isequal(cellstr(p.Labels), {'1', '2', '3'});
  % EdgeColor: 'flat', 'none' or a color
  p.EdgeColor = 'flat';
  assert_isequal(p.EdgeColor, 'flat');
  p.EdgeColor = 'none';
  assert_isequal(p.EdgeColor, 'none');
  p.EdgeColor = [1 0 0];
  assert_isequal(p.EdgeColor, [1 0 0]);
  % without names, the default names are used and the style stays 'percent'
  q = ctor{1}(figure('Visible', 'off'), [1.5 2.25 3]);
  assert_isequal(q.LabelStyle, 'percent');
  q.LabelStyle = 'namedata';
  assert_isequal(cellstr(q.Labels), {'data1 (1.5)', 'data2 (2.25)', 'data3 (3)'});
  q.Names = ["x" "y" "z"];
  assert_isequal(cellstr(q.Labels), {'x (1.5)', 'y (2.25)', 'z (3)'});
  close all
end
%=============================================================================
f = figure('Visible', 'off');
b = bubblecloud(f, [1 2 3]);
assert_isapprox(b.EdgeColor, [0.1294 0.1294 0.1294], 1e-4);
b.EdgeColor = 'flat';
assert_isequal(b.EdgeColor, 'flat');
% each bubble edge takes the color of its group, its face being that color shown through FaceAlpha
% (the bubbles are drawn again when EdgeColor changes)
bubbles = findall(b.Children, 'Type', 'patch');
assert_isfalse(isempty(bubbles));
for k = 1:numel(bubbles)
  assert_isequal(bubbles(k).EdgeColor, bubbles(k).FaceColor);
  assert_isapprox(double(bubbles(k).FaceAlpha), double(b.FaceAlpha), 1e-12);
end
b.EdgeColor = 'none';
bubbles = findall(b.Children, 'Type', 'patch');
assert_isequal(bubbles(1).EdgeColor, 'none');
c = bubblecloud(figure('Visible', 'off'), [1 2 3], 'EdgeColor', 'flat');
assert_isequal(c.EdgeColor, 'flat');
close all
%=============================================================================
