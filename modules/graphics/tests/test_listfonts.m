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
fonts = listfonts();
asserts.istrue(iscellstr(fonts));
asserts.isequal(size(fonts, 2), 1);
% sorted without case, each name once
[~, order] = sort(lower(fonts));
asserts.isequal(order, (1:numel(fonts))');
asserts.isequal(numel(unique(lower(fonts))), numel(fonts));
% the generic names are always there
generic = {'Courier', 'Helvetica', 'Monospaced', 'MS Sans Serif', 'SansSerif', 'Serif', 'Times'};
asserts.istrue(all(ismember(generic, fonts)));
%=============================================================================
% the font of an object is added when missing
f = figure('Visible', 'off');
t = text(0, 0, 'a', 'FontName', 'ZZZ Not A Font');
withText = listfonts(t);
asserts.isequal(numel(withText), numel(fonts) + 1);
asserts.istrue(any(strcmp(withText, 'ZZZ Not A Font')));
asserts.isequal(withText{end}, 'ZZZ Not A Font');
set(t, 'FontName', 'Helvetica');
asserts.isequal(listfonts(t), fonts);
% an object without a font, or a value that is not one, changes nothing
asserts.isequal(listfonts(f), fonts);
asserts.isequal(listfonts(5), fonts);
close(f);
%=============================================================================
% the list is read once
tic();
for k = 1:20
  listfonts();
end
asserts.istrue(toc() < 2);
%=============================================================================
