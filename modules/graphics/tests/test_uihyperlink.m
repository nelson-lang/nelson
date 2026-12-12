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
% uihyperlink: defaults of the reference, visited color and click callback
uf = uifigure('Visible', 'off');
hl = uihyperlink(uf);
assert_isequal(hl.Type, 'uihyperlink');
assert_isequal(hl.Text, 'Hyperlink');
assert_isequal(hl.Position, [100 100 70 22]);
assert_isequal(hl.FontWeight, 'bold');
assert_isequal(hl.FontName, 'Helvetica');
assert_isequal(hl.FontSize, 12);
assert_isapprox(hl.FontColor, [0.0667 0.4431 0.7451], 1e-4);
assert_isapprox(hl.VisitedColor, [0.5216 0.0863 0.8196], 1e-4);
assert_isequal(hl.BackgroundColor, 'none');
assert_isequal(hl.HorizontalAlignment, 'left');
assert_isequal(hl.VerticalAlignment, 'center');
assert_isequal(char(hl.WordWrap), 'off');
assert_isequal(hl.URL, '');
assert_isfalse(any(strcmp(properties(hl), 'Units')));
%=============================================================================
hl.URL = 'https://example.com';
hl.Text = 'Example';
c = controlOfStyle(jsondecode(nelson.graphics.internal.webDisplayList(uf)), 'hyperlink');
assert_isequal(c.text, 'Example');
assert_isequal(c.data.url, 'https://example.com');
assert_isequal(c.foreground, 'rgb(17,113,190)');
%=============================================================================
% a click runs HyperlinkClickedFcn and turns the link to VisitedColor
hl.HyperlinkClickedFcn = @(src, event) set(src, 'UserData', event.EventName);
nelson.graphics.internal.webUicontrolAction(hl, 0, '');
drawnow();
assert_isequal(hl.UserData, 'HyperlinkClicked');
c = controlOfStyle(jsondecode(nelson.graphics.internal.webDisplayList(uf)), 'hyperlink');
assert_isequal(c.foreground, 'rgb(133,22,209)');
delete(uf);
%=============================================================================
%=============================================================================
function c = controlOfStyle(dl, style)
  c = [];
  controls = dl.controls;
  for k = 1:numel(controls)
    if iscell(controls)
      item = controls{k};
    else
      item = controls(k);
    end
    if strcmp(item.style, style)
      c = item;
      return
    end
  end
end
%=============================================================================
