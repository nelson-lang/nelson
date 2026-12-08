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
% TitlePosition 'leftbottom' / 'centerbottom' / 'rightbottom': InnerPosition counts
% the title band at the bottom edge, the title is still drawn at the top left.
%=============================================================================
for ctor = {@uipanel, @uibuttongroup}
  f = figure('Visible', 'off', 'Position', [100 100 300 250]);
  p = ctor{1}(f, 'Units', 'pixels', 'Position', [20 20 200 120], 'Title', 'Hello');
  topInner = p.InnerPosition;
  topGap = (20 + 120) - (topInner(2) + topInner(4));
  bottomGap = topInner(2) - 20;
  topFrame = getframe(f);
  for v = {'leftbottom', 'centerbottom', 'rightbottom'}
    p.TitlePosition = v{1};
    assert_isequal(p.TitlePosition, v{1});
    inner = p.InnerPosition;
    assert_isapprox(inner([1 3 4]), topInner([1 3 4]), 1e-9);
    % the gaps above and below the inner area are swapped
    assert_isapprox(inner(2) - 20, topGap, 1e-9);
    assert_isapprox((20 + 120) - (inner(2) + inner(4)), bottomGap, 1e-9);
    frame = getframe(f);
    % drawn as 'lefttop'
    assert_isequal(frame.cdata, topFrame.cdata);
  end
  p.TitlePosition = 'lefttop';
  assert_isapprox(p.InnerPosition, topInner, 1e-9);
  delete(f);
end
%=============================================================================
% the same values in a uifigure
uf = uifigure('Visible', 'off');
p = uipanel(uf, 'Title', 'Hello');
p.TitlePosition = 'centerbottom';
assert_isequal(p.TitlePosition, 'centerbottom');
delete(uf);
%=============================================================================
