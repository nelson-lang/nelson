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
imfmt = imformats('tiff');
skip_testsuite(isempty(imfmt), _('No TIFF format supported.'))
%=============================================================================
path_dest = tempname();
mkdir(path_dest);
path_dest = [path_dest, '/'];
images_path = [modulepath('graphics', 'tests'), '/images/'];
[img, map, alpha] = imread([images_path, 'winter-fox-64x64-indexed8.png']);
%=============================================================================
imwrite(img, map, [path_dest, 'image-tiff.tiff'], 'tiff');
asserts.istrue(isfile([path_dest, 'image-tiff.tiff']));
%=============================================================================
% gray levels stay one channel, 8 and 16 bits
gray = uint8(magic(8));
imwrite(gray, [path_dest, 'gray8.tif']);
asserts.isequal(imread([path_dest, 'gray8.tif']), gray);
gray16 = uint16(magic(8) * 1000);
imwrite(gray16, [path_dest, 'gray16.tif']);
asserts.isequal(imread([path_dest, 'gray16.tif']), gray16);
%=============================================================================
