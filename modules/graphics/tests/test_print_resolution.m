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
% print writes 150 dots per inch, or the resolution given with '-r': 96 dots per inch is
% one pixel per figure pixel.
%=============================================================================
figureSize = [560 420];
f = figure('Visible', 'off', 'Position', [50 50 figureSize], 'Color', [1 1 1]);
ax = axes('Parent', f);
plot(ax, 1:10);
folder = [tempdir(), 'test_print_resolution'];
if ~isfolder(folder)
  mkdir(folder);
end
%=============================================================================
target = [folder, '/screen.png'];
print(f, target, '-dpng', '-r96');
assert_isequal(size(imread(target)), [figureSize(2) figureSize(1) 3]);
target = [folder, '/default.png'];
print(f, target, '-dpng');
assert_isequal(size(imread(target)), [ceil(figureSize(2) * 150 / 96) ceil(figureSize(1) * 150 / 96) 3]);
target = [folder, '/fine.png'];
print(f, target, '-dpng', '-r300');
assert_isequal(size(imread(target)), [ceil(figureSize(2) * 300 / 96) ceil(figureSize(1) * 300 / 96) 3]);
% the extension of the device is added to a name without one
print(f, [folder, '/named'], '-dpng', '-r96');
assert_istrue(isfile([folder, '/named.png']));
assert_isequal(size(imread([folder, '/named.png'])), [figureSize(2) figureSize(1) 3]);
% other image formats take the resolution too
target = [folder, '/screen.jpg'];
print(f, target, '-djpeg', '-r96');
assert_isequal(size(imread(target)), [figureSize(2) figureSize(1) 3]);
target = [folder, '/half.bmp'];
print(f, target, '-dbmp', '-r48');
assert_isequal(size(imread(target)), [figureSize(2) / 2 figureSize(1) / 2 3]);
%=============================================================================
% the drawing is the same at every resolution: the plot box keeps its place
box96 = plotBox(imread([folder, '/screen.png']));
box300 = plotBox(imread([folder, '/fine.png']));
assert_istrue(all(abs(box300 * 96 / 300 - box96) <= 1.5));
%=============================================================================
assert_checkerror('print(f, [folder, ''/bad.png''], ''-dpng'', ''-rabc'')', ...
  'Invalid resolution: -rabc', 'Nelson:print:invalidResolution');
close(f);
rmdir(folder, 's');
%=============================================================================
% [left top right bottom] of the box of the axes in an image: its long dark lines
function box = plotBox(image)
  dark = all(image < 128, 3);
  cols = find(sum(dark, 1) > size(image, 1) / 2);
  rows = find(sum(dark, 2) > size(image, 2) / 2);
  assert_isfalse(isempty(cols) || isempty(rows));
  box = [min(cols), min(rows), max(cols), max(rows)];
end
%=============================================================================
