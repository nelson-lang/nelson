%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--ADV-CLI MODE-->
%=============================================================================
% 'Reduce' subsamples a TIFF file too large for the screen
folder = tempname();
mkdir(folder);
cleanup = onCleanup(@() rmdir(folder, 's'));
screen = get(groot, 'ScreenSize');
rows = 2 * (screen(4) - 141) + 1;
cols = 50;
im = uint8(mod((1:rows)' + (1:cols), 256));
name = fullfile(folder, 'tall.tif');
imwrite(im, name);
f = figure('Visible', 'off');
lastwarn('');
h = imshow(name, 'Reduce', true);
[~, id] = lastwarn();
assert_isequal(id, 'Nelson:imshow:reducingImage');
% three pixels out of every one shown, centered, at their coordinates in the full image
n = floor((rows - 1) / 3);
rowStart = round((rows - (n - 1) * 3) / 2);
m = floor((cols - 1) / 3);
colStart = round((cols - (m - 1) * 3) / 2);
assert_isequal(size(h.CData), [n m]);
assert_isequal(h.CData, im(rowStart:3:rowStart + (n - 1) * 3, colStart:3:colStart + (m - 1) * 3));
assert_isequal(h.YData, [rowStart, rowStart + (n - 1) * 3]);
assert_isequal(h.XData, [colStart, colStart + (m - 1) * 3]);
close(f);
%=============================================================================
% an image that fits is shown whole, without warning
small = fullfile(folder, 'small.tif');
imwrite(uint8(magic(20)), small);
f = figure('Visible', 'off');
lastwarn('');
h = imshow(small, 'Reduce', true);
assert_isequal(lastwarn(), '');
assert_isequal(size(h.CData), [20 20]);
h = imshow(uint8(magic(20)), 'Reduce', false);
assert_isequal(size(h.CData), [20 20]);
close(f);
%=============================================================================
% errors
png = fullfile(folder, 'small.png');
imwrite(uint8(magic(20)), png);
assert_checkerror('imshow(uint8(magic(4)), ''Reduce'', true)', ...
  getString(message('Nelson:imshow:reduceNeedsFilename')), 'Nelson:imshow:reduceNeedsFilename');
assert_checkerror('imshow(png, ''Reduce'', true)', ...
  getString(message('Nelson:imshow:reduceNeedsTiff')), 'Nelson:imshow:reduceNeedsTiff');
assert_checkerror('imshow(uint8(magic(4)), ''Reduce'', ''on'')', ...
  getString(message('Nelson:imshow:invalidReduce')), 'Nelson:imshow:invalidReduce');
%=============================================================================
