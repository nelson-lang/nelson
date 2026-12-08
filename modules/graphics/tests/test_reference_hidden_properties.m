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
% Hidden properties kept by the reference: isprop sees them, properties does
% not list them, they hold the reference values, refuse the wrong words and a
% <Name>Mode turns 'manual' once <Name> is set.
%=============================================================================
function test_reference_hidden_properties()
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  hold(ax, 'on');
  %---------------------------------------------------------------------------
  % seen by isprop, not listed by properties
  names = {'ColorMode', 'HitTest', 'PositionMode', 'ScreenPixelsPerInch', 'Selected'};
  for k = 1:numel(names)
    assert_istrue(isprop(f, names{k}));
    assert_isfalse(any(strcmp(properties(f), names{k})));
  end
  assert_istrue(isprop(ax, 'Padding'));
  assert_isfalse(any(strcmp(properties(ax), 'Padding')));
  %---------------------------------------------------------------------------
  % values of a new object
  assert_isequal(f.ColorMode, 'auto');
  assert_istrue(f.HitTest == 'on');
  assert_istrue(f.Selected == 'off');
  assert_isequal(f.ScreenPixelsPerInch, get(groot, 'ScreenPixelsPerInch'));
  assert_isequal(ax.ColorMode, 'auto');
  assert_isequal(ax.Padding, 'normalized');
  %---------------------------------------------------------------------------
  % a mode turns manual when its property is set
  f.Color = [1 1 1];
  assert_isequal(f.ColorMode, 'manual');
  f.Position = f.Position;
  assert_isequal(f.PositionMode, 'manual');
  ax.Color = [1 1 1];
  assert_isequal(ax.ColorMode, 'manual');
  lt = light(ax);
  assert_isequal(lt.PositionMode, 'auto');
  lt.Position = [1 1 1];
  assert_isequal(lt.PositionMode, 'manual');
  assert_istrue(lt.Clipping == 'on');
  sf = surface(ax, peaks(4));
  assert_isequal(sf.FaceColorMode, 'auto');
  assert_isequal(sf.ZDataMode, 'manual');
  sf.FaceColor = 'r';
  assert_isequal(sf.FaceColorMode, 'manual');
  sf.Marker = 'o';
  assert_isequal(sf.MarkerMode, 'manual');
  pa = patch(ax, [0 1 1], [0 0 1], 'r');
  assert_isequal(pa.FaceColorMode, 'manual');
  assert_isequal(pa.ZDataMode, 'auto');
  im = image(ax, magic(3));
  assert_isequal(im.XDataMode, 'auto');
  assert_isequal(im.CDataMode, 'manual');
  im.XData = [1 3];
  assert_isequal(im.XDataMode, 'manual');
  b = bar(ax, 1:3);
  assert_isequal(b.CDataMapping, 'scaled');
  assert_isequal(b.YDataMode, 'manual');
  t = text(ax, 0, 0, 'a');
  assert_isequal(t.Layer, 'middle');
  assert_isequal(t.DisplayName, '');
  assert_isequal(t.LineStyleMode, 'auto');
  %---------------------------------------------------------------------------
  % values refused
  assert_istrue(refused(f, 'ColorMode', 'zzz'));
  assert_istrue(refused(f, 'HitTest', 'zzz'));
  assert_istrue(refused(f, 'ScreenPixelsPerInch', 72));
  assert_istrue(refused(ax, 'Padding', 'pixels'));
  assert_isfalse(refused(ax, 'Padding', 'tight'));
  assert_istrue(refused(t, 'Layer', 'zzz'));
  assert_isfalse(refused(t, 'Layer', 'front'));
  assert_istrue(refused(b, 'CDataMapping', 'zzz'));
  lg = legend(ax);
  assert_isequal(lg.CLim, [0 1]);
  assert_isequal(lg.CLimMode, 'auto');
  assert_isequal(lg.FontUnits, 'points');
  assert_istrue(refused(lg, 'CLim', [1 0]));
  lg.CLim = [0 2];
  assert_isequal(lg.CLimMode, 'manual');
  assert_istrue(refused(lg, 'FontUnits', 'zzz'));
  %---------------------------------------------------------------------------
  % polar axes keep ColorMode 'auto' until the user sets Color
  fp = figure('Visible', 'off');
  px = polaraxes(fp);
  assert_isequal(px.ColorMode, 'auto');
  px.Color = [1 0 0];
  assert_isequal(px.ColorMode, 'manual');
  delete(fp);
  delete(f);
  %---------------------------------------------------------------------------
  % ui components
  uf = uifigure('Visible', 'off');
  assert_isequal(uf.ColorMode, 'auto');
  up = uipanel(uf);
  assert_isequal(up.FontSizeMode, 'auto');
  assert_istrue(up.SelectionHighlight == 'on');
  tb = uitable(uf);
  assert_isequal(tb.Extent, [0 0 340 340]);
  assert_istrue(refused(tb, 'Extent', [0 0 1 1]));
  tg = uitabgroup(uf);
  tt = uitab(tg);
  assert_isequal(tt.FontName, 'Helvetica');
  assert_isequal(tt.FontAngle, 'normal');
  assert_isequal(tt.FontWeight, 'normal');
  assert_isapprox(tt.FontColor, [0.1294 0.1294 0.1294], 1e-4);
  assert_istrue(refused(tt, 'FontAngle', 'zzz'));
  delete(uf);
  f = figure('Visible', 'off');
  uc = uicontrol(f);
  assert_isequal(uc.FontSizeMode, 'auto');
  uc.FontSize = 12;
  assert_isequal(uc.FontSizeMode, 'manual');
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
