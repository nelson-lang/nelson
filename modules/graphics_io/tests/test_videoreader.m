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
% VideoReader: frames, current time and errors, on files written by VideoWriter.
function test_videoreader()
  folder = tempname();
  mkdir(folder);
  cleanup = onCleanup(@() rmdir(folder, 's'));
  name = fullfile(folder, 'r3.avi');
  v = VideoWriter(name, 'Uncompressed AVI');
  v.FrameRate = 10;
  open(v);
  for k = 1:3
    writeVideo(v, uint8(k * 10 + reshape(0:5 * 7 * 3 - 1, 5, 7, 3)));
  end
  close(v);
  checkProperties(name);
  checkReadFrame(name);
  checkRead(name);
  checkGrayAndMotionJpeg(folder);
  checkErrors(folder, name);
end
%=============================================================================
function checkProperties(name)
  r = VideoReader(name);
  assert_isequal(fieldnames(get(r))', {'Duration', 'Name', 'Path', 'BitsPerPixel', 'FrameRate', ...
    'Height', 'NumFrames', 'VideoFormat', 'Width', 'Tag', 'UserData', 'CurrentTime'});
  assert_isequal(r.Name, 'r3.avi');
  assert_isapprox(r.Duration, 0.3, 1e-12);
  assert_isequal([r.Width, r.Height, r.NumFrames, r.BitsPerPixel, r.FrameRate], [7 5 3 24 10]);
  assert_isequal(r.VideoFormat, 'RGB24');
  r.Tag = 'x';
  r.UserData = 5;
  assert_isequal({r.Tag, r.UserData}, {'x', 5});
  text = evalc('disp(r)');
  assert_istrue(contains(text, '            Name: ''r3.avi'''));
  assert_istrue(contains(text, '       NumFrames: 3'));
  r = VideoReader(name, 'CurrentTime', 0.1);
  assert_isapprox(r.CurrentTime, 0.1, 1e-12);
end
%=============================================================================
function checkReadFrame(name)
  r = VideoReader(name);
  assert_istrue(hasFrame(r));
  frame = readFrame(r);
  assert_isequal(size(frame), [5 7 3]);
  assert_isequal(frame, uint8(10 + reshape(0:5 * 7 * 3 - 1, 5, 7, 3)));
  assert_isapprox(r.CurrentTime, 0.1, 1e-12);
  frame = readFrame(r, 'native');
  assert_isequal(class(frame), 'uint8');
  readFrame(r);
  assert_isfalse(hasFrame(r));
  assert_isapprox(r.CurrentTime, 0.3, 1e-12);
  % a time inside a frame reads that frame
  r.CurrentTime = 0.15;
  frame = readFrame(r);
  assert_isequal(frame(1), uint8(20));
  assert_isapprox(r.CurrentTime, 0.2, 1e-12);
end
%=============================================================================
function checkRead(name)
  r = VideoReader(name);
  frames = read(r);
  assert_isequal(size(frames), [5 7 3 3]);
  assert_isequal(squeeze(frames(1, 1, 1, :))', uint8([10 20 30]));
  assert_isequal(size(read(r, 2)), [5 7 3]);
  assert_isequal(size(read(r, [2 3])), [5 7 3 2]);
  assert_isequal(size(read(r, [2 Inf])), [5 7 3 2]);
  last = read(r, Inf);
  assert_isequal(last(1), uint8(30));
  assert_isequal(class(read(r, 1, 'native')), 'uint8');
end
%=============================================================================
function checkGrayAndMotionJpeg(folder)
  % 8-bit frames come back as gray levels of the palette, or as indices with 'native'
  name = fullfile(folder, 'g.avi');
  v = VideoWriter(name, 'Indexed AVI');
  v.Colormap = gray(16);
  open(v);
  writeVideo(v, uint8([0 1; 2 15]));
  close(v);
  r = VideoReader(name);
  assert_isequal(r.VideoFormat, 'Grayscale');
  assert_isequal(r.BitsPerPixel, 8);
  assert_isequal(readFrame(r), uint8([0 17; 34 255]));
  native = read(r, 1, 'native');
  assert_isequal(native.cdata, uint8([0 1; 2 15]));
  assert_isapprox(native.colormap, gray(16), 1e-2);
  % Motion JPEG at the default quality keeps a smooth image close to the original
  [x, y] = meshgrid(linspace(0, 1, 64), linspace(0, 1, 48));
  image = uint8(255 * cat(3, x, y, (x + y) / 2));
  name = fullfile(folder, 'm.avi');
  v = VideoWriter(name);
  open(v);
  writeVideo(v, image);
  close(v);
  r = VideoReader(name);
  frame = readFrame(r);
  error2 = mean((double(frame(:)) - double(image(:))) .^ 2);
  assert_istrue(10 * log10(255 ^ 2 / error2) > 35);
end
%=============================================================================
function checkErrors(folder, name)
  r = VideoReader(name);
  r.CurrentTime = 0.3;
  checkThrows(@() readFrame(r), 'Nelson:VideoReader:endOfFile');
  checkThrows(@() set(r, 'CurrentTime', 0.5), 'Nelson:VideoReader:invalidCurrentTime');
  checkThrows(@() read(r, 4), 'Nelson:VideoReader:frameOutOfRange');
  checkThrows(@() read(r, 0), 'Nelson:VideoReader:invalidFrameIndex');
  checkThrows(@() set(r, 'Width', 3), 'Nelson:VideoReader:notSettable');
  checkThrows(@() readFrame(r, 'other'), 'Nelson:VideoReader:invalidOutputFormat');
  checkThrows(@() VideoReader(fullfile(folder, 'nope.avi')), 'Nelson:VideoReader:fileNotFound');
  bad = fullfile(folder, 'bad.avi');
  fid = fopen(bad, 'w');
  fwrite(fid, 'hello');
  fclose(fid);
  checkThrows(@() VideoReader(bad), 'Nelson:VideoReader:cannotRead');
end
%=============================================================================
function checkThrows(fn, id)
  try
    fn();
  catch e
    assert_isequal(e.identifier, id);
    return;
  end
  error('test:noError', 'No error for %s', id);
end
%=============================================================================
