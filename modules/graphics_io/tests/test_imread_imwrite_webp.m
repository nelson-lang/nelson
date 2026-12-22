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
directory = tempname();
mkdir(directory);
cleanup = onCleanup(@() rmdir(directory, 's'));

% A lossless RGBA fixture encoded with cwebp. The reader detects it by content.
fixture = fullfile(directory, 'fixture.bin');
bytes = nelson.io.base64decode(['UklGRjwAAABXRUJQVlA4TDAAAAAvAUAAEB8gECA49D9jQyBAsOL/', ...
  'kYCg6LvhBAJEgwkvqqwHYylXDbIBylRhFtH/2AE=']);
fid = fopen(fixture, 'wb');
fwrite(fid, bytes, 'uint8');
fclose(fid);
[rgb, map, alpha] = imread(fixture);
expected = cat(3, uint8([255, 0; 0, 34]), uint8([0, 255; 0, 80]), uint8([0, 0; 255, 130]));
asserts.isequal(rgb, expected);
asserts.istrue(isempty(map));
asserts.isequal(alpha, uint8([17, 55; 128, 255]));

filename = fullfile(directory, 'image.webp');
source = repmat(reshape(uint8([64, 128, 192]), 1, 1, 3), 12, 16);
sourceAlpha = repmat(uint8([24, 80, 160, 255]), 12, 4);
imwrite(source, filename, 'Quality', 100, 'Alpha', sourceAlpha);
[decoded, map, decodedAlpha] = imread(filename);
asserts.isequal(size(decoded), size(source));
asserts.isequal(class(decoded), 'uint8');
asserts.istrue(isempty(map));
asserts.isequal(decodedAlpha, sourceAlpha);
% RGB is encoded with lossy compression even at the highest quality setting.
asserts.istrue(max(abs(double(decoded(:)) - double(source(:)))) <= 6);

fid = fopen(filename, 'rb');
signature = fread(fid, 12, '*uint8').';
fclose(fid);
asserts.isequal(char(signature([1:4, 9:12])), 'RIFFWEBP');
%=============================================================================
