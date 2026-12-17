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
% A uilabel is placed in its box by its HorizontalAlignment and
% VerticalAlignment, in its font; the text of a uicontrol sits at the top.
%=============================================================================
u = uifigure('Visible', 'off');
uilabel(u, 'Text', 'default');
uilabel(u, 'Text', 'placed', 'HorizontalAlignment', 'right', ...
  'VerticalAlignment', 'bottom', 'FontName', 'Times New Roman', 'FontWeight', 'bold', ...
  'FontAngle', 'italic');
s = jsondecode(char(nelson.graphics.internal.webDisplayList(u)));
controls = s.controls;
if ~iscell(controls)
  controls = num2cell(controls);
end
for k = 1:numel(controls)
  c = controls{k};
  if strcmp(c.text, 'default')
    assert_isequal(c.hAlign, 'left');
    assert_isequal(c.vAlign, 'center');
    % Helvetica uses the bundled metric twin.
    assert_istrue(contains(c.fontFamily, 'Liberation Sans'));
  else
    assert_isequal(c.hAlign, 'right');
    assert_isequal(c.vAlign, 'bottom');
    assert_istrue(contains(c.fontFamily, 'Liberation Serif'));
    assert_istrue(c.bold);
    assert_istrue(c.italic);
  end
end
%=============================================================================
f = figure('Visible', 'off');
uicontrol(f, 'Style', 'text', 'String', 'top');
s = jsondecode(char(nelson.graphics.internal.webDisplayList(f)));
c = s.controls;
if iscell(c)
  c = c{1};
end
assert_isequal(c(1).vAlign, 'top');
%=============================================================================
