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
% VideoWriter: AVI files identical to those of the reference, properties, errors.
function test_videowriter()
  folder = tempname();
  mkdir(folder);
  cleanup = onCleanup(@() rmdir(folder, 's'));
  checkReferenceBytes(folder);
  checkStructure(folder);
  checkOpenDmlSegments(folder);
  checkDefaults(folder);
  checkFileNames(folder);
  checkFrameData(folder);
  checkErrors(folder);
  checkDisplay(folder);
end
%=============================================================================
function checkReferenceBytes(folder)
  % the same frames give the same bytes as the files of the reference
  v = VideoWriter(fullfile(folder, 'odd.avi'), 'Uncompressed AVI');
  open(v);
  writeVideo(v, uint8(reshape(0:3 * 5 * 7 - 1, 5, 7, 3)));
  close(v);
  assert_isequal(sha256(fullfile(folder, 'odd.avi'), '-file'), ...
    '88a4290169e29578716486fceb94f367aa4f05d08d2942795bbe50eceea0a24b');
  v = VideoWriter(fullfile(folder, 'g.avi'), 'Grayscale AVI');
  open(v);
  writeVideo(v, zeros(4, 6, 'uint8'));
  writeVideo(v, 0.5 * ones(4, 6));
  writeVideo(v, struct('cdata', zeros(4, 6, 'uint8'), 'colormap', []));
  close(v);
  assert_isequal(sha256(fullfile(folder, 'g.avi'), '-file'), ...
    '0f35048c3579d2b4f39ed6fdc7e17a5e3d7e905add9f759cecb248edcca01a3f');
  v = VideoWriter(fullfile(folder, 'ix2.avi'), 'Indexed AVI');
  v.Colormap = gray(16);
  open(v);
  writeVideo(v, uint8([0 1; 2 15]));
  close(v);
  assert_isequal(sha256(fullfile(folder, 'ix2.avi'), '-file'), ...
    'a4aa2411f3de9c4d54196bdc942e59bed16062cd11deb7da9ff5891d20f24932');
  % Motion JPEG at 12.5 frames per second: a JPEG of odd size ends with a zero byte
  v = VideoWriter(fullfile(folder, 'e2.avi'));
  v.FrameRate = 12.5;
  open(v);
  writeVideo(v, zeros(4, 6, 3, 'uint8'));
  writeVideo(v, zeros(4, 6, 'uint8'));
  writeVideo(v, ones(4, 6, 3, 'single'));
  writeVideo(v, zeros(4, 6, 3, 5, 'uint8'));
  writeVideo(v, struct('cdata', zeros(4, 6, 3, 'uint8'), 'colormap', []));
  writeVideo(v, [struct('cdata', zeros(4, 6, 3, 'uint8'), 'colormap', []), ...
    struct('cdata', zeros(4, 6, 3, 'uint8'), 'colormap', [])]);
  assert_isequal(v.FrameCount, 11);
  assert_isapprox(v.Duration, 0.88, 1e-12);
  close(v);
  assert_isequal(sha256(fullfile(folder, 'e2.avi'), '-file'), ...
    '3e047be1bb69254b6fb54ea10b82904ed9f48c24edd7f84603550f6741de250e');
end
%=============================================================================
function checkStructure(folder)
  % RIFF AVI: headers padded so that the movie list starts at byte 65812, a standard index
  % at the end of the movie list, then the legacy index
  chunks = riffChunks(fullfile(folder, 'e2.avi'));
  assert_isequal(chunks(1).id, 'RIFF');
  assert_isequal(chunks(1).type, 'AVI ');
  movie = chunks(strcmp({chunks.type}, 'movi'));
  assert_isequal(movie.offset, 65812);
  ids = {chunks.id};
  assert_isequal(nnz(strcmp(ids, '00dc')), 11);
  assert_isequal(nnz(strcmp(ids, 'ix00')), 1);
  assert_isequal(nnz(strcmp(ids, 'idx1')), 1);
  assert_isequal(nnz(strcmp(ids, 'indx')), 1);
  assert_isequal(nnz(strcmp({chunks.type}, 'odml')), 1);
end
%=============================================================================
function checkOpenDmlSegments(folder)
  % past the segment size, the frames go to AVIX lists, read back in order
  name = fullfile(folder, 'segments.avi');
  id = nelson.graphics.internal.videoWriterOpen(name, 'Uncompressed AVI', 30, 75, [], 1000);
  frames = zeros(8, 8, 3, 20, 'uint8');
  for k = 1:20
    frames(:, :, :, k) = uint8(mod(k * 7 + reshape(0:191, 8, 8, 3), 256));
  end
  nelson.graphics.internal.videoWriterWrite(id, frames);
  nelson.graphics.internal.videoWriterClose(id);
  chunks = riffChunks(name);
  segments = chunks(strcmp({chunks.id}, 'RIFF'));
  assert_istrue(numel(segments) > 1);
  assert_isequal(unique({segments(2:end).type}), {'AVIX'});
  assert_isequal(nnz(strcmp({chunks.id}, 'ix00')), numel(segments));
  r = VideoReader(name);
  assert_isequal(r.NumFrames, 20);
  assert_isequal(read(r), frames);
end
%=============================================================================
function checkDefaults(folder)
  % the properties of each profile, in the order get lists them
  v = VideoWriter(fullfile(folder, 'a'));
  assert_isequal(fieldnames(get(v))', {'Duration', 'Filename', 'Path', 'FileFormat', ...
    'ColorChannels', 'Width', 'Quality', 'VideoFormat', 'VideoBitsPerPixel', 'Height', ...
    'FrameRate', 'VideoCompressionMethod', 'FrameCount'});
  assert_isequal(v.Quality, 75);
  assert_isequal(v.FrameRate, 30);
  assert_isequal(v.VideoCompressionMethod, 'Motion JPEG');
  assert_isequal(v.Width, []);
  v = VideoWriter(fullfile(folder, 'a'), 'Indexed AVI');
  assert_isequal(fieldnames(get(v))', {'Duration', 'Filename', 'Path', 'FileFormat', ...
    'ColorChannels', 'Width', 'VideoFormat', 'VideoBitsPerPixel', 'Colormap', 'Height', ...
    'FrameRate', 'VideoCompressionMethod', 'FrameCount'});
  assert_isequal([v.ColorChannels, v.VideoBitsPerPixel], [1 8]);
  assert_isequal(v.VideoFormat, 'Indexed');
  v = VideoWriter(fullfile(folder, 'a'), 'Archival');
  assert_isequal(v.Filename, 'a.mj2');
  assert_isequal(v.LosslessCompression, true);
  assert_isequal(v.CompressionRatio, 10);
  assert_isequal(v.ColorChannels, []);
  v = VideoWriter(fullfile(folder, 'a'), 'MPEG-4');
  assert_isequal(v.Filename, 'a.mp4');
  assert_isequal(v.VideoCompressionMethod, 'H.264');
  profiles = VideoWriter.getProfiles();
  assert_isequal({profiles.Name}, {'Archival', 'Motion JPEG 2000', 'Motion JPEG AVI', ...
    'Grayscale AVI', 'Indexed AVI', 'MPEG-4', 'Uncompressed AVI'});
  u = VideoWriter(fullfile(folder, 'a'), 'uncompressed avi');
  assert_isequal(fieldnames(set(u)), {'FrameRate'});
  set(u, 'FrameRate', 10);
  assert_isequal(get(u, 'FrameRate'), 10);
end
%=============================================================================
function checkFileNames(folder)
  v = VideoWriter(fullfile(folder, 'x.foo'));
  assert_isequal(v.Filename, 'x.foo.avi');
  v = VideoWriter(fullfile(folder, 'x.AVI'));
  assert_isequal(v.Filename, 'x.AVI');
  assert_isequal(v.FileFormat, 'avi');
  v = VideoWriter(string(fullfile(folder, 'y')), "Grayscale AVI");
  assert_isequal(v.Filename, 'y.avi');
  here = pwd();
  cd(folder);
  v = VideoWriter('relative');
  cd(here);
  assert_isequal(v.Path, folder);
end
%=============================================================================
function checkFrameData(folder)
  v = VideoWriter(fullfile(folder, 'data.avi'), 'Uncompressed AVI');
  open(v);
  writeVideo(v, 0.5 * ones(2, 3, 3));
  assert_isequal([v.Width, v.Height, v.FrameCount], [3 2 1]);
  writeVideo(v, uint8(200 * ones(2, 3)));
  close(v);
  r = VideoReader(fullfile(folder, 'data.avi'));
  frames = read(r);
  assert_isequal(frames(:, :, :, 1), uint8(128 * ones(2, 3, 3)));
  assert_isequal(frames(:, :, :, 2), uint8(200 * ones(2, 3, 3)));
  % an indexed frame takes the colormap given with it; double indices start at 1
  v = VideoWriter(fullfile(folder, 'indexed.avi'), 'Indexed AVI');
  open(v);
  writeVideo(v, struct('cdata', [1 2; 3 4], 'colormap', [0 0 0; 1 0 0; 0 1 0; 0 0 1]));
  assert_isequal(size(v.Colormap), [4 3]);
  close(v);
  r = VideoReader(fullfile(folder, 'indexed.avi'));
  assert_isequal(r.VideoFormat, 'Indexed');
  native = readFrame(r, 'native');
  assert_isequal(native.cdata, uint8([0 1; 2 3]));
  r.CurrentTime = 0;
  assert_isequal(readFrame(r), uint8(cat(3, [0 255; 0 0], [0 0; 255 0], [0 0; 0 255])));
end
%=============================================================================
function checkErrors(folder)
  assert_checkerror('VideoWriter()', _('A file name is required.'), 'Nelson:VideoWriter:noFileName');
  assert_checkerror('VideoWriter(3)', _('File name must be a character vector or a string scalar.'), ...
    'Nelson:VideoWriter:invalidFileName');
  assert_checkerror('VideoWriter(''a'', ''Foo'')', _('Unknown video profile.'), 'Nelson:VideoWriter:unknownProfile');
  v = VideoWriter(fullfile(folder, 'e.avi'));
  checkThrows(@() set(v, 'Quality', -1), 'Nelson:VideoWriter:invalidQuality');
  checkThrows(@() set(v, 'Quality', 101), 'Nelson:VideoWriter:invalidQuality');
  checkThrows(@() set(v, 'Quality', 50.5), 'Nelson:VideoWriter:invalidQuality');
  checkThrows(@() set(v, 'FrameRate', 0), 'Nelson:VideoWriter:invalidFrameRate');
  checkThrows(@() set(v, 'FrameRate', [1 2]), 'Nelson:VideoWriter:invalidFrameRate');
  checkThrows(@() set(v, 'Colormap', gray(3)), 'Nelson:VideoWriter:unknownProperty');
  checkThrows(@() writeVideo(v, zeros(4, 6, 3, 'uint8')), 'Nelson:VideoWriter:notOpen');
  open(v);
  open(v);
  checkThrows(@() set(v, 'FrameRate', 10), 'Nelson:VideoWriter:propertySetAfterOpen');
  writeVideo(v, zeros(4, 6, 3, 'uint8'));
  checkThrows(@() writeVideo(v, zeros(4, 8, 3, 'uint8')), 'Nelson:VideoWriter:frameSize');
  checkThrows(@() writeVideo(v, 1.5 * ones(4, 6, 3)), 'Nelson:VideoWriter:frameRange');
  checkThrows(@() writeVideo(v, ones(4, 6, 3, 'int16')), 'Nelson:VideoWriter:invalidFrameClass');
  checkThrows(@() writeVideo(v, true(4, 6, 3)), 'Nelson:VideoWriter:invalidFrameClass');
  checkThrows(@() writeVideo(v, []), 'Nelson:VideoWriter:emptyFrame');
  close(v);
  close(v);
  checkThrows(@() writeVideo(v, zeros(4, 6, 3, 'uint8')), 'Nelson:VideoWriter:notOpen');
  g = VideoWriter(fullfile(folder, 'g2.avi'), 'Grayscale AVI');
  open(g);
  checkThrows(@() writeVideo(g, zeros(4, 6, 3, 'uint8')), 'Nelson:VideoWriter:singleChannelFrames');
  writeVideo(g, zeros(4, 6, 'uint8'));
  close(g);
  x = VideoWriter(fullfile(folder, 'x2.avi'), 'Indexed AVI');
  checkThrows(@() set(x, 'Colormap', [2 0 0]), 'Nelson:VideoWriter:invalidColormap');
  checkThrows(@() set(x, 'Colormap', zeros(300, 3)), 'Nelson:VideoWriter:invalidColormap');
  open(x);
  checkThrows(@() writeVideo(x, zeros(4, 6, 'uint8')), 'Nelson:VideoWriter:colormapRequired');
  writeVideo(x, struct('cdata', zeros(4, 6, 'uint8'), 'colormap', gray(2)));
  close(x);
  % a writer closed without frames warns
  e = VideoWriter(fullfile(folder, 'empty.avi'));
  open(e);
  lastwarn('');
  state = warning('off', 'Nelson:VideoWriter:noFrames');
  close(e);
  warning(state);
  [~, id] = lastwarn();
  assert_isequal(id, 'Nelson:VideoWriter:noFrames');
end
%=============================================================================
function checkDisplay(folder)
  v = VideoWriter(fullfile(folder, 'd1.avi'));
  v.FrameRate = 29.97;
  open(v);
  writeVideo(v, zeros(4, 6, 3, 'uint8'));
  writeVideo(v, zeros(4, 6, 3, 'uint8'));
  text = evalc('disp(v)');
  close(v);
  assert_istrue(contains(text, 'General Properties:'));
  assert_istrue(contains(text, 'Video Properties:'));
  assert_istrue(contains(text, ['       Filename:                 ''d1.avi''']));
  assert_istrue(contains(text, ['       Duration:                 0.066733']));
  assert_istrue(contains(text, ['       FrameRate:                29.97']));
  assert_istrue(contains(text, ['       Quality:                  75']));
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
function chunks = riffChunks(filename)
  % every chunk of an AVI file: identifier, list type and offset
  fid = fopen(filename, 'r');
  bytes = fread(fid, Inf, 'uint8=>uint8')';
  fclose(fid);
  chunks = struct('id', {}, 'type', {}, 'offset', {});
  chunks = walk(bytes, 0, numel(bytes), chunks);
end
%=============================================================================
function chunks = walk(bytes, offset, stop, chunks)
  while offset + 8 <= stop
    id = char(bytes(offset + (1:4)));
    size = double(typecast(bytes(offset + (5:8)), 'uint32'));
    type = '';
    if any(strcmp(id, {'RIFF', 'LIST'}))
      type = char(bytes(offset + (9:12)));
    end
    chunks(end + 1) = struct('id', id, 'type', type, 'offset', offset); %#ok<AGROW>
    if ~isempty(type)
      chunks = walk(bytes, offset + 12, offset + 8 + size, chunks);
    end
    offset = offset + 8 + size + mod(size, 2);
  end
end
%=============================================================================
