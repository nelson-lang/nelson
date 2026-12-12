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
% VideoWriter and VideoReader with the MPEG-4 profile (H.264 codec of the system).
skip_testsuite(~nelson.graphics.internal.videoCodecAvailable('encoder'), 'No H.264 encoder on this system.');
folder = tempname();
mkdir(folder);
cleanup = onCleanup(@() rmdir(folder, 's'));
[x, y] = meshgrid(linspace(0, 1, 160), linspace(0, 1, 120));
base = uint8(255 * cat(3, x, y, (x + y) / 2));
psnr = @(a, b) 10 * log10(255 ^ 2 / mean((double(a(:)) - double(b(:))) .^ 2));
%=============================================================================
% frames, frame rate and duration as the container stores them: 100 ns units per frame
name = fullfile(folder, 'shift.mp4');
v = VideoWriter(name, 'MPEG-4');
assert_isequal(v.Filename, 'shift.mp4');
open(v);
for k = 1:60
  writeVideo(v, circshift(base, 2 * k, 2));
end
assert_isequal([v.Width, v.Height, v.FrameCount], [160 120 60]);
close(v);
r = VideoReader(name);
assert_isequal([r.Width, r.Height, r.NumFrames, r.BitsPerPixel], [160 120 60 24]);
assert_isequal(r.FrameRate, 30);
assert_isapprox(r.Duration, 59999 / 30000, 1e-12);
assert_isequal(r.VideoFormat, 'RGB24');
frames = read(r);
assert_isequal(size(frames), [120 160 3 60]);
for k = [1 20 60]
  assert_istrue(psnr(frames(:, :, :, k), circshift(base, 2 * k, 2)) > 35);
end
%=============================================================================
% random access gives the frames of sequential reading
assert_isequal(read(r, [31 35]), frames(:, :, :, 31:35));
assert_isequal(read(r, 3), frames(:, :, :, 3));
assert_isequal(read(r, Inf), frames(:, :, :, 60));
r.CurrentTime = 1.5;
assert_isequal(readFrame(r), frames(:, :, :, 46));
assert_isapprox(r.CurrentTime, 46 / 30, 1e-12);
%=============================================================================
% 29.97 frames per second is the NTSC rate
name = fullfile(folder, 'ntsc.mp4');
v = VideoWriter(name, 'MPEG-4');
v.FrameRate = 29.97;
open(v);
writeVideo(v, zeros(64, 64, 3, 10, 'uint8'));
close(v);
r = VideoReader(name);
assert_isapprox(r.FrameRate, 30000 / 1001, 1e-12);
assert_isapprox(r.Duration, 9999 / 29970, 1e-12);
assert_isequal(r.NumFrames, 10);
%=============================================================================
% odd sides get a black row or column, with a warning
name = fullfile(folder, 'odd.mp4');
v = VideoWriter(name, 'MPEG-4');
open(v);
lastwarn('');
state = warning('off', 'Nelson:VideoWriter:mpeg4FramePadded');
writeVideo(v, uint8(200 * ones(33, 35, 3)));
warning(state);
[~, id] = lastwarn();
assert_isequal(id, 'Nelson:VideoWriter:mpeg4FramePadded');
assert_isequal([v.Width, v.Height], [36 34]);
writeVideo(v, uint8(200 * ones(33, 35, 3)));
close(v);
r = VideoReader(name);
frame = readFrame(r);
assert_isequal(size(frame), [34 36 3]);
assert_istrue(all(abs(double(frame(1:30, 1:30, :)) - 200) <= 3, 'all'));
assert_istrue(all(frame(34, 1:30, :) < 60, 'all'));
%=============================================================================
% an indexed frame takes the colors of its colormap
name = fullfile(folder, 'indexed.mp4');
v = VideoWriter(name, 'MPEG-4');
open(v);
writeVideo(v, struct('cdata', uint8(ones(64, 64)), 'colormap', [0 0 0; 1 0 0]));
writeVideo(v, struct('cdata', 2 * ones(64, 64), 'colormap', [0 0 0; 0 1 0]));
close(v);
r = VideoReader(name);
frames = read(r);
assert_istrue(all(abs(double(squeeze(frames(32, 32, :, 1))') - [255 0 0]) <= 6));
assert_istrue(all(abs(double(squeeze(frames(32, 32, :, 2))') - [0 255 0]) <= 6));
%=============================================================================
% limits of the profile; the files stay without frames
state = warning('off', 'Nelson:VideoWriter:noFrames');
limitsMessage = _('MPEG-4 frames must be at least 33 pixels wide and high, at most 4096x2304 pixels in all, at a frame rate of at most 172 frames per second.');
v = VideoWriter(fullfile(folder, 'small.mp4'), 'MPEG-4');
open(v);
assert_checkerror('writeVideo(v, zeros(32, 64, 3, ''uint8''))', ...
  limitsMessage, ...
  'Nelson:VideoWriter:mpeg4Limits');
close(v);
v = VideoWriter(fullfile(folder, 'fast.mp4'), 'MPEG-4');
v.FrameRate = 173;
open(v);
assert_checkerror('writeVideo(v, zeros(64, 64, 3, ''uint8''))', ...
  limitsMessage, ...
  'Nelson:VideoWriter:mpeg4Limits');
close(v);
warning(state);
%=============================================================================
% a missing codec, simulated by the environment
setenv('NELSON_VIDEO_WITHOUT_H264', '1');
v = VideoWriter(fullfile(folder, 'none.mp4'), 'MPEG-4');
try
  open(v);
  id = '';
catch e
  id = e.identifier;
end
try
  VideoReader(fullfile(folder, 'shift.mp4'));
  readerId = '';
catch e
  readerId = e.identifier;
end
available = nelson.graphics.internal.videoCodecAvailable('decoder');
setenv('NELSON_VIDEO_WITHOUT_H264', '');
assert_isequal(id, 'Nelson:VideoWriter:codecUnavailable');
assert_isequal(readerId, 'Nelson:VideoReader:codecUnavailable');
assert_isfalse(available);
assert_istrue(nelson.graphics.internal.videoCodecAvailable('decoder'));
formats = VideoReader.getFileFormats();
assert_isequal({formats.Extension}, {'avi', 'm4v', 'mp4'});
%=============================================================================
