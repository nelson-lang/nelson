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
f = figure('Visible', 'off', 'Position', [100 100 600 400]);
ax = axes(f, 'Units', 'pixels', 'Position', [1 1 600 400], 'Visible', 'off');
%=============================================================================
% a name the fonts do not know is measured with the serif face
unknown = textSize(ax, 'WWWWiiii', 'ZZZ Not A Font', 20);
times = textSize(ax, 'WWWWiiii', 'Times New Roman', 20);
helvetica = textSize(ax, 'WWWWiiii', 'Helvetica', 20);
asserts.isequal(unknown, times);
asserts.isfalse(isequal(unknown, helvetica));
%=============================================================================
% an installed family is measured with its own face
if ispc()
  fonts = listfonts();
  if any(strcmp(fonts, 'Verdana'))
    asserts.isequal(textSize(ax, 'WWWWiiii', 'Verdana', 40), [270 65]);
    asserts.isequal(textSize(ax, 'WWWWiiii', 'verdana', 40), [270 65]);
  end
  if any(strcmp(fonts, 'Georgia'))
    asserts.isequal(textSize(ax, 'Hg', 'Georgia', 40), [71 61]);
    asserts.isequal(textSize(ax, 'Hg', 'Georgia', 12), [22 19]);
  end
  if any(strcmp(fonts, 'Calibri'))
    asserts.isequal(textSize(ax, 'Hg', 'Calibri', 20), [30 32]);
  end
end
%=============================================================================
% the standard names keep their faces
asserts.isequal(textSize(ax, 'Hg', 'Helvetica', 40), textSize(ax, 'Hg', 'Arial', 40));
asserts.isequal(textSize(ax, 'Hg', 'Courier', 20), textSize(ax, 'Hg', 'Courier New', 20));
close(f);
%=============================================================================
function sz = textSize(ax, txt, fontName, fontSize)
  t = text(ax, 100, 100, txt, 'Units', 'pixels', 'FontName', fontName, 'FontSize', fontSize, 'Interpreter', 'none');
  e = t.Extent;
  sz = round(e(3:4));
  delete(t);
end
%=============================================================================
