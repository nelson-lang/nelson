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
% set() refuses the values the property cannot take (words outside an
% enumeration, logical or integer values, wrong signs, sizes or classes) and
% keeps accepting the valid ones.
%=============================================================================
function test_property_value_rules()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f);
  % the objects below stay in the axes together
  hold(ax, 'on');
  uf = uifigure('Visible', 'off');
  %---------------------------------------------------------------------------
  % enumerations: whole words, case ignored
  assert_istrue(refused(f, 'Pointer', 'zzz'));
  assert_istrue(refused(f, 'Pointer', ''));
  assert_isfalse(refused(f, 'Pointer', 'hand'));
  assert_istrue(refused(f, 'Renderer', 'zzz'));
  assert_isfalse(refused(f, 'Renderer', 'opengl'));
  assert_istrue(refused(ax, 'ColorScale', 'zzz'));
  assert_isfalse(refused(ax, 'ColorScale', 'log'));
  assert_istrue(refused(ax, 'TitleHorizontalAlignment', ''));
  l = line(ax, 1:3, 1:3);
  assert_istrue(refused(l, 'LineJoin', 'zzz'));
  assert_isfalse(refused(l, 'LineJoin', 'miter'));
  assert_istrue(refused(l, 'Marker', ''));
  s = scatter(ax, 1:3, 1:3);
  assert_istrue(refused(s, 'XJitter', 'zzz'));
  assert_isfalse(refused(s, 'XJitter', 'rand'));
  assert_istrue(refused(s, 'XJitterDirection', 'zzz'));
  %---------------------------------------------------------------------------
  % numeric scalars: logical values, integer classes, signs and ranges
  assert_istrue(refused(l, 'LineWidth', true));
  assert_isfalse(refused(l, 'LineWidth', int8(2)));
  assert_istrue(refused(l, 'MarkerSize', true));
  assert_istrue(refused(ax, 'XTickLabelRotation', int8(5)));
  assert_isfalse(refused(ax, 'XTickLabelRotation', -1));
  assert_istrue(refused(ax, 'MinorGridAlpha', -1));
  assert_isfalse(refused(ax, 'MinorGridAlpha', true));
  sf = surface(ax, peaks(5));
  assert_istrue(refused(sf, 'AmbientStrength', true));
  assert_istrue(refused(sf, 'AmbientStrength', 2));
  assert_isfalse(refused(sf, 'AmbientStrength', 0.5));
  assert_istrue(refused(sf, 'FaceAlpha', NaN));
  assert_isfalse(refused(sf, 'FaceAlpha', 'flat'));
  t = text(ax, 0.5, 0.5, 'hi');
  assert_istrue(refused(t, 'Rotation', 1e308));
  assert_isfalse(refused(t, 'Rotation', 1e20));
  assert_istrue(refused(t, 'Margin', -1));
  assert_istrue(refused(l, 'SeriesIndex', 2^31));
  assert_istrue(refused(l, 'SeriesIndex', 1.5));
  assert_isfalse(refused(l, 'SeriesIndex', 0));
  assert_isfalse(refused(l, 'SeriesIndex', 1e5));
  %---------------------------------------------------------------------------
  % arrays: shapes and values
  assert_istrue(refused(l, 'XData', ones(2, 2)));
  assert_isfalse(refused(l, 'XData', [1; 2; 3]));
  assert_istrue(refused(l, 'MarkerIndices', 0));
  assert_isfalse(refused(l, 'MarkerIndices', [1; 2]));
  assert_istrue(refused(ax, 'XTick', ones(2, 2)));
  assert_isfalse(refused(ax, 'XTick', [1; 2]));
  assert_istrue(refused(ax, 'Alphamap', ones(2, 2)));
  assert_istrue(refused(ax, 'Alphamap', []));
  assert_isfalse(refused(ax, 'Alphamap', [0 1]'));
  assert_istrue(refused(s, 'SizeData', 0));
  assert_istrue(refused(s, 'SizeData', ones(3, 3)));
  assert_isfalse(refused(s, 'SizeData', [1; 2; 3]));
  assert_istrue(refused(sf, 'VertexNormals', ones(5, 5, 2)));
  assert_isfalse(refused(sf, 'VertexNormals', ones(5, 5, 3)));
  pa = patch(ax, [0 1 1], [0 0 1], 'r');
  assert_istrue(refused(pa, 'FaceVertexCData', ones(3, 2)));
  assert_isfalse(refused(pa, 'FaceVertexCData', ones(3, 1)));
  assert_istrue(refused(pa, 'FaceVertexAlphaData', ones(3, 2)));
  assert_isfalse(refused(pa, 'FaceVertexAlphaData', ones(3, 1)));
  ht = hgtransform(ax);
  assert_istrue(refused(ht, 'Matrix', true(4)));
  assert_istrue(refused(ht, 'Matrix', 1:7));
  assert_isfalse(refused(ht, 'Matrix', single(eye(4))));
  assert_istrue(refused(f, 'PointerShapeCData', ones(8)));
  assert_isfalse(refused(f, 'PointerShapeCData', ones(16)));
  %---------------------------------------------------------------------------
  % text and formats
  assert_istrue(refused(ax, 'FontName', ''));
  m = uimenu(f);
  assert_istrue(refused(m, 'Accelerator', 'AB'));
  assert_isfalse(refused(m, 'Accelerator', 'a'));
  assert_isfalse(refused(f, 'CurrentCharacter', 'a'));
  assert_istrue(refused(f, 'CurrentCharacter', ''));
  ne = uieditfield(uf, 'numeric');
  assert_istrue(refused(ne, 'ValueDisplayFormat', 'abc'));
  assert_isfalse(refused(ne, 'ValueDisplayFormat', 'abc %f'));
  dp = uidatepicker(uf);
  assert_istrue(refused(dp, 'DisplayFormat', 'HH:mm'));
  assert_isfalse(refused(dp, 'DisplayFormat', 'dd/MM/yyyy'));
  assert_istrue(refused(dp, 'DisabledDaysOfWeek', 8));
  assert_isfalse(refused(dp, 'DisabledDaysOfWeek', {'Monday'}));
  %---------------------------------------------------------------------------
  % ui components
  g = uigridlayout(uf);
  assert_istrue(refused(g, 'ColumnWidth', '1x'));
  assert_istrue(refused(g, 'ColumnWidth', {-1}));
  assert_isfalse(refused(g, 'ColumnWidth', {'1x', 'fit', 100}));
  ga = uigauge(uf);
  assert_istrue(refused(ga, 'ScaleColorLimits', [50 0]));
  assert_isfalse(refused(ga, 'ScaleColorLimits', [0 50; 50 100]));
  assert_isfalse(refused(ga, 'ScaleColors', [1 0 0; 0 1 0]));
  assert_istrue(refused(ga, 'MajorTicks', ones(2, 2)));
  tb = uitable(f, 'Data', magic(3));
  assert_istrue(refused(tb, 'Selection', [2 4]));
  assert_istrue(refused(tb, 'Selection', 2));
  assert_isfalse(refused(tb, 'Selection', [2 3; 3 3]));
  assert_istrue(refused(tb, 'ColumnEditable', 1));
  assert_isfalse(refused(tb, 'ColumnEditable', [true false true]));
  assert_isfalse(refused(tb, 'ColumnFormat', {'numeric'}));
  b = uibutton(uf);
  assert_istrue(refused(b, 'Icon', ones(3, 3)));
  assert_isfalse(refused(b, 'Icon', uint8(ones(3, 3, 3))));
  %---------------------------------------------------------------------------
  % table variables: a chart made from arrays refuses one for the data it was given
  assert_istrue(refused(s, 'XVariable', 'zzz'));
  assert_isfalse(refused(s, 'XVariable', ''));
  assert_isfalse(refused(s, 'ZVariable', 'zzz'));
  %---------------------------------------------------------------------------
  % Children only reorders
  assert_istrue(refused(f, 'Children', []));
  assert_istrue(refused(f, 'Children', ''));
  assert_isfalse(refused(f, 'Children', flipud(f.Children)));
  %---------------------------------------------------------------------------
  % the refused value leaves the property as it was
  ax.ColorScale = 'linear';
  assert_istrue(refused(ax, 'ColorScale', 'zzz'));
  assert_isequal(ax.ColorScale, 'linear');
  delete(uf);
  delete(f);
  %---------------------------------------------------------------------------
  % charts
  f = figure('Visible', 'off');
  dc = donutchart(f, [1 2 3]);
  assert_isfalse(refused(dc, 'Names', {1, 2}));
  assert_istrue(refused(dc, 'Names', 'zzz'));
  assert_isfalse(refused(dc, 'Names', {'a', 'b', 'c'}));
  assert_istrue(refused(dc, 'NumDisplayWedges', 0));
  delete(dc);
  sp = stackedplot(f, magic(4));
  assert_istrue(refused(sp, 'DisplayLabels', {'a'}));
  assert_isfalse(refused(sp, 'DisplayLabels', {'a', 'b', 'c', 'd'}));
  assert_istrue(refused(sp, 'DisplayVariables', {'zzz'}));
  delete(sp);
  pp = parallelplot(f, magic(4));
  assert_isfalse(refused(pp, 'DataNormalization', 'Range'));
  assert_istrue(refused(pp, 'DataNormalization', 'ran'));
  assert_isfalse(refused(pp, 'CoordinateData', [1 4]));
  assert_istrue(refused(pp, 'CoordinateData', 5));
  delete(f);
end
%=============================================================================
function tf = refused(h, name, value)
  tf = false;
  try
    set(h, name, value);
  catch
    tf = true;
  end
end
%=============================================================================
