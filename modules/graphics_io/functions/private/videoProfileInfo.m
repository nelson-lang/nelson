%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function info = videoProfileInfo(profile)
  % the description and default properties of a VideoWriter profile (case ignored)
  if ~(ischar(profile) && isrow(profile)) && ~(isstring(profile) && isscalar(profile))
    error('Nelson:VideoWriter:unknownProfile', 'Unknown video profile.');
  end
  info = struct('Name', '', 'Description', '', 'FileExtensions', {{}}, 'ColorChannels', [], ...
    'VideoFormat', [], 'VideoBitsPerPixel', [], 'FrameRate', 30, 'VideoCompressionMethod', '', ...
    'Quality', [], 'Colormap', [], 'CompressionRatio', [], 'LosslessCompression', [], 'MJ2BitDepth', []);
  switch lower(char(profile))
    case 'archival'
      info = mj2(info, 'Archival', 'Lossless JPEG 2000 compression.', true);
    case 'motion jpeg 2000'
      info = mj2(info, 'Motion JPEG 2000', 'JPEG 2000 compression.', false);
    case 'motion jpeg avi'
      info = avi(info, 'Motion JPEG AVI', 'AVI file, each frame compressed as a JPEG image.', 3, 'RGB24', 'Motion JPEG');
      info.Quality = 75;
    case 'grayscale avi'
      info = avi(info, 'Grayscale AVI', 'AVI file of 8-bit gray levels, not compressed.', 1, 'Grayscale', 'None');
    case 'indexed avi'
      info = avi(info, 'Indexed AVI', 'AVI file of 8-bit colormap indices, not compressed.', 1, 'Indexed', 'None');
    case 'mpeg-4'
      info = avi(info, 'MPEG-4', 'MPEG-4 file, H.264 compression.', 3, 'RGB24', 'H.264');
      info.FileExtensions = {'.mp4', '.m4v'};
      info.Quality = 75;
    case 'uncompressed avi'
      info = avi(info, 'Uncompressed AVI', 'AVI file of 24-bit RGB pixels, not compressed.', 3, 'RGB24', 'None');
    otherwise
      error('Nelson:VideoWriter:unknownProfile', 'Unknown video profile.');
  end
end
%=============================================================================
function info = avi(info, name, description, channels, format, method)
  info.Name = name;
  info.Description = description;
  info.FileExtensions = {'.avi'};
  info.ColorChannels = channels;
  info.VideoFormat = format;
  info.VideoBitsPerPixel = 8 * channels;
  info.VideoCompressionMethod = method;
end
%=============================================================================
function info = mj2(info, name, description, lossless)
  info.Name = name;
  info.Description = description;
  info.FileExtensions = {'.mj2'};
  info.VideoCompressionMethod = 'Motion JPEG 2000';
  info.CompressionRatio = 10;
  info.LosslessCompression = lossless;
end
%=============================================================================
