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
A = uint8(reshape(1:12, 3, 4));
C = uint8(200 * ones(4, 2));
% the grid: ceil(sqrt(n * height / width)) columns, near square
asserts.isequal(size(imtile({A, A, A})), [6 8]);
asserts.isequal(size(imtile({A, A, A, A, A, A, A})), [9 12]);
asserts.isequal(size(imtile({A, A, A, A, A, A, A, A, A, A})), [12 12]);
asserts.isequal(size(imtile({C, C, C, C, C})), [8 8]);
asserts.isequal(size(imtile(zeros(3, 3, 1, 7))), [9 9]);
% row by row, the empty cells black
out = imtile({A, A, A});
asserts.isequal(out, [A, A; A, zeros(3, 4, 'uint8')]);
asserts.isequal(class(out), 'uint8');
%=============================================================================
% a frame of another shape keeps its shape, centered in the cell of the first image
out = imtile({A, C});
asserts.isequal(out(:, 5:8), uint8([0 200 200 0; 0 200 200 0; 0 200 200 0]));
%=============================================================================
% GridSize, NaN for the other count; a small grid keeps the first images
asserts.isequal(size(imtile({A, A, A}, 'GridSize', [1 3])), [3 12]);
asserts.isequal(size(imtile({A, A, A}, 'GridSize', [3 NaN])), [9 4]);
S = cat(4, A, A + 1, A + 2, A + 3, A + 4);
out = imtile(S, 'GridSize', [2 2]);
asserts.isequal(out, [A, A + 1; A + 2, A + 3]);
% Frames
out = imtile(S, 'Frames', [1 3 5]);
asserts.isequal(out, [A, A + 2; A + 4, zeros(3, 4, 'uint8')]);
%=============================================================================
% BorderSize around each cell
out = imtile({A, A, A}, 'BorderSize', 1);
asserts.isequal(size(out), [10 12]);
asserts.isequal(out(2:4, 2:5), A);
asserts.isequal(out(1, :), zeros(1, 12, 'uint8'));
out = imtile({A, A}, 'BorderSize', [1 2]);
asserts.isequal(size(out), [5 16]);
asserts.isequal(out(2:4, 11:14), A);
% a background other than black gives RGB
out = imtile({A, A, A}, 'BorderSize', [1 2], 'BackgroundColor', 'w');
asserts.isequal(size(out), [10 16 3]);
asserts.isequal(out(1, 1, :), uint8(cat(3, 255, 255, 255)));
asserts.isequal(out(2:4, 3:6, 2), A);
out = imtile({A, A, A}, 'BackgroundColor', [1 0 0]);
asserts.isequal(squeeze(out(end, end, :))', uint8([255 0 0]));
out = imtile({A, A, A}, 'BackgroundColor', 'yellow');
asserts.isequal(squeeze(out(end, end, :))', uint8([255 255 0]));
msg = 'BackgroundColor must be a color name or an RGB triplet.';
assert_checkerror('imtile({A}, ''BackgroundColor'', ''mauve'')', msg, 'Nelson:imtile:invalidColor');
%=============================================================================
% ThumbnailSize
out = imtile({A, A, A}, 'ThumbnailSize', [2 2]);
asserts.isequal(size(out), [4 4]);
asserts.isequal(imtile({A, C}, 'ThumbnailSize', []), imtile({A, C}));
%=============================================================================
% classes and color: gray with RGB gives RGB, logical gives double, indexed gives RGB
rgb = uint8(cat(3, A, A, 255 - A));
out = imtile({rgb, A});
asserts.isequal(size(out), [3 8 3]);
asserts.isequal(out(:, 5:8, 3), A);
asserts.isequal(out(:, 1:4, 3), 255 - A);
asserts.isequal(class(imtile({A > 5, A > 5})), 'double');
D = [0.1 0.2; 0.3 0.4];
asserts.isequal(imtile({D, D / 2}), [D, D / 2]);
map = [0 0 0; 1 0 0; 0 1 0; 0 0 1];
out = imtile(uint8([0 1; 2 3]), map);
asserts.isequal(size(out), [2 2 3]);
asserts.isequal(out(:, :, 1), [0 1; 0 0]);
% file names
f1 = [tempdir(), 'test_imtile_1.png'];
f2 = [tempdir(), 'test_imtile_2.png'];
imwrite(A, f1);
imwrite(A + 10, f2);
asserts.isequal(imtile({f1, f2}), [A, A + 10]);
asserts.isequal(imtile(string({f1, f2})), [A, A + 10]);
delete(f1);
delete(f2);
%=============================================================================
assert_checkerror('imtile(3, ''GridSize'', [1 1 1])', 'GridSize must have two elements.', 'Nelson:imtile:invalidSize');
msg = ['Unknown option. Expected GridSize, Frames, ThumbnailSize, ', ...
  'ThumbnailInterpolation, BorderSize or BackgroundColor.'];
assert_checkerror('imtile({A, A}, ''Bogus'', 1)', msg, 'Nelson:imtile:invalidOption');
msg = 'Frames must be indices from 1 to the number of images.';
assert_checkerror('imtile(S, ''Frames'', 9)', msg, 'Nelson:imtile:invalidFrames');
msg = 'BorderSize must be one or two nonnegative integers.';
assert_checkerror('imtile({A}, ''BorderSize'', -1)', msg, 'Nelson:imtile:invalidBorder');
msg = 'Images must be numeric or logical arrays, a cell array of images or file names.';
assert_checkerror('imtile(struct())', msg, 'Nelson:imtile:invalidImages');
%=============================================================================
