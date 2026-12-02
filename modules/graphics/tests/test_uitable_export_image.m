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
fig = uifigure('Visible', 'off', 'Name', 'uitable export', ...
  'Position', [100 100 760 380], 'Color', [1 1 1]);
expected = magic(4);
direct = uitable(fig, 'Data', expected, ...
  'ColumnName', {'A', 'B', 'C', 'D'}, 'Position', [20 40 330 300]);
group = uitabgroup(fig, 'Position', [390 40 350 300]);
tab = uitab(group, 'Title', 'Nested');
nested = uitable(tab, 'Data', expected, ...
  'ColumnName', {'A', 'B', 'C', 'D'}, 'Position', [10 10 320 250]);
drawnow();

assert_isequal(direct.DisplayData, expected);
assert_isequal(nested.DisplayData, expected);

frame = getframe(fig);
saved = save_image(fig);

% Blank cells keep the layout: only the cell text differs between both captures.
blank = repmat({''}, 4, 4);
direct.Data = blank;
nested.Data = blank;
drawnow();
blankFrame = getframe(fig);
blankSaved = save_image(fig);

assert_uitable_regions_have_text(frame.cdata, blankFrame.cdata);
assert_uitable_regions_have_text(saved, blankSaved);

delete(fig);
%=============================================================================
function img = save_image(fig)
  imageName = [tempname(), '.png'];
  saveas(fig, imageName);
  assert_istrue(isfile(imageName));
  img = imread(imageName);
  rmfile(imageName);
end
%=============================================================================
function assert_uitable_regions_have_text(withText, withoutText)
  % A darkness threshold depends on the stem width of the platform font: thin
  % stems are smoothed into light grey. The changed pixels do not.
  assert_isequal(size(withText), size(withoutText));
  scale = size(withText, 2) / 760;
  regions = {[40 340 20 350], [80 330 400 720]};
  for k = 1:numel(regions)
    r = max(1, round(regions{k} * scale));
    a = withText(r(1):r(2), r(3):r(4), :);
    b = withoutText(r(1):r(2), r(3):r(4), :);
    assert_istrue(nnz(any(a ~= b, 3)) > 50);
  end
end
%=============================================================================
