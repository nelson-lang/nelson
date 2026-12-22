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
filename = [tempname(), '.gif'];
cleanup = onCleanup(@() rmfile(filename));
red = zeros(2, 3, 3, 'uint8');
red(:, :, 1) = 255;
blue = zeros(2, 3, 3, 'uint8');
blue(:, :, 3) = 255;
alpha = uint8([255, 0, 255; 255, 255, 255]);

imwrite(red, filename, 'gif', 'Alpha', alpha, 'LoopCount', 3, 'DelayTime', 0.12);
imwrite(blue, filename, 'gif', 'WriteMode', 'append', 'DelayTime', 0.34);

[first, map, decodedAlpha] = imread(filename);
if ~isempty(map)
  first = uint8(round(255 * reshape(map(double(first(:)) + 1, :), size(red))));
end
asserts.isequal(size(first), size(red));
asserts.isequal(decodedAlpha, alpha);
for channel = 1:3
  actual = first(:, :, channel);
  expected = red(:, :, channel);
  asserts.isequal(actual(alpha > 0), expected(alpha > 0));
end

fid = fopen(filename, 'rb');
bytes = fread(fid, '*uint8').';
fclose(fid);
asserts.isequal(char(bytes(1:6)), 'GIF89a');
asserts.isequal(bytes(end), uint8(59));
loopCandidates = find(bytes(1:end-15) == uint8('N'));
loopExtension = loopCandidates(arrayfun(@(at) ...
  isequal(bytes(at + (0:10)), uint8('NETSCAPE2.0')), loopCandidates));
asserts.isequal(numel(loopExtension), 1);
asserts.isequal(bytes(loopExtension + (11:15)), uint8([3, 1, 3, 0, 0]));
frameControls = find(bytes(1:end-2) == 33 & bytes(2:end-1) == 249 & bytes(3:end) == 4);
asserts.isequal(numel(frameControls), 2);
asserts.isequal(bytes(frameControls(1) + (4:5)), uint8([12, 0]));
asserts.isequal(bytes(frameControls(2) + (4:5)), uint8([34, 0]));
%=============================================================================
% Interlaced fixture with a distinct color pattern for each display row.
fixture = [tempname(), '.gif'];
cleanupFixture = onCleanup(@() rmfile(fixture));
bytes = nelson.io.base64decode('R0lGODdhAgAIAJEAAP8AAAD/AAAA/wAAACwAAAAAAgAIAEACCIQlIRPAOkYBADs=');
fid = fopen(fixture, 'wb');
fwrite(fid, bytes, 'uint8');
fclose(fid);
[indices, map] = imread(fixture);
asserts.isequal(size(indices), [8, 2]);
colors = uint8([255, 0, 0; 0, 255, 0; 0, 0, 255; 0, 0, 0]);
rows = (0:7).';
expectedColors = [mod(rows, 4), floor(rows / 2)] + 1;
asserts.isequal(uint8(round(255 * map(double(indices(:)) + 1, :))), ...
  colors(expectedColors(:), :));
%=============================================================================
