%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef (Sealed) VideoWriter < handle & nelson.mixin.CustomDisplay
  % Writes video files frame by frame: AVI (Motion JPEG, uncompressed, grayscale, indexed).
  properties (Dependent, SetAccess = private)
    Duration
  end
  properties (SetAccess = private)
    Filename = ''
    Path = ''
  end
  properties (Dependent, SetAccess = private)
    FileFormat
  end
  properties (SetAccess = private)
    VideoBitsPerPixel = []
    VideoCompressionMethod = ''
  end
  properties
    FrameRate = 30
  end
  properties (SetAccess = private)
    Width = []
    Height = []
    FrameCount = 0
    ColorChannels = []
    VideoFormat = []
  end
  % properties of some profiles only
  properties (Dependent, Hidden)
    Quality
    Colormap
    CompressionRatio
    LosslessCompression
    MJ2BitDepth
  end
  properties (Access = private, Hidden)
    Profile = ''
    Values = struct('Quality', 75, 'Colormap', [], 'CompressionRatio', 10, ...
      'LosslessCompression', false, 'MJ2BitDepth', [])
    Id = 0
  end
  methods
    function obj = VideoWriter(filename, profile)
      if nargin < 1
        error('Nelson:VideoWriter:noFileName', 'A file name is required.');
      end
      if ~(ischar(filename) && (isrow(filename) || isempty(filename))) && ~(isstring(filename) && isscalar(filename))
        error('Nelson:VideoWriter:invalidFileName', 'File name must be a character vector or a string scalar.');
      end
      if nargin < 2
        profile = 'Motion JPEG AVI';
      end
      info = videoProfileInfo(profile);
      obj.Profile = info.Name;
      [folder, name, extension] = fileparts(char(filename));
      if ~any(strcmpi(extension, info.FileExtensions))
        name = [name, extension];
        extension = info.FileExtensions{1};
      end
      obj.Filename = [name, extension];
      obj.Path = absoluteFolder(folder);
      obj.ColorChannels = info.ColorChannels;
      obj.VideoFormat = info.VideoFormat;
      obj.VideoBitsPerPixel = info.VideoBitsPerPixel;
      obj.VideoCompressionMethod = info.VideoCompressionMethod;
      obj.Values.LosslessCompression = isequal(info.LosslessCompression, true);
    end

    function value = get.Duration(obj)
      value = obj.FrameCount / obj.FrameRate;
    end

    function value = get.FileFormat(obj)
      [~, ~, extension] = fileparts(obj.Filename);
      value = lower(extension(2:end));
    end

    function set.FrameRate(obj, value)
      checkClosed(obj, 'FrameRate');
      if ~isnumeric(value) || ~isscalar(value) || ~isreal(value) || ~(value > 0) || ~isfinite(value)
        error('Nelson:VideoWriter:invalidFrameRate', 'FrameRate must be a positive finite scalar.');
      end
      obj.FrameRate = double(value);
    end

    function value = get.Quality(obj)
      value = profileValue(obj, 'Quality');
    end

    function set.Quality(obj, value)
      profileValue(obj, 'Quality');
      checkClosed(obj, 'Quality');
      if ~isnumeric(value) || ~isscalar(value) || ~isreal(value) || value ~= fix(value) || value < 0 || value > 100
        error('Nelson:VideoWriter:invalidQuality', 'Quality must be an integer from 0 to 100.');
      end
      obj.Values.Quality = double(value);
    end

    function value = get.Colormap(obj)
      value = profileValue(obj, 'Colormap');
    end

    function set.Colormap(obj, value)
      profileValue(obj, 'Colormap');
      checkClosed(obj, 'Colormap');
      obj.Values.Colormap = checkColormap(value);
    end

    function value = get.CompressionRatio(obj)
      value = profileValue(obj, 'CompressionRatio');
    end

    function set.CompressionRatio(obj, value)
      profileValue(obj, 'CompressionRatio');
      checkClosed(obj, 'CompressionRatio');
      if ~isnumeric(value) || ~isscalar(value) || ~isreal(value) || ~(value >= 1) || ~isfinite(value)
        error('Nelson:VideoWriter:invalidCompressionRatio', 'CompressionRatio must be a finite scalar of at least 1.');
      end
      obj.Values.CompressionRatio = double(value);
    end

    function value = get.LosslessCompression(obj)
      value = profileValue(obj, 'LosslessCompression');
    end

    function set.LosslessCompression(obj, value)
      profileValue(obj, 'LosslessCompression');
      checkClosed(obj, 'LosslessCompression');
      if ~isscalar(value) || ~(islogical(value) || isnumeric(value))
        error('Nelson:VideoWriter:invalidLosslessCompression', 'LosslessCompression must be true or false.');
      end
      obj.Values.LosslessCompression = logical(value);
    end

    function value = get.MJ2BitDepth(obj)
      value = profileValue(obj, 'MJ2BitDepth');
    end

    function set.MJ2BitDepth(obj, value)
      profileValue(obj, 'MJ2BitDepth');
      checkClosed(obj, 'MJ2BitDepth');
      if ~isnumeric(value) || ~isscalar(value) || value ~= fix(value) || value < 1 || value > 16
        error('Nelson:VideoWriter:invalidMJ2BitDepth', 'MJ2BitDepth must be an integer from 1 to 16.');
      end
      obj.Values.MJ2BitDepth = double(value);
    end

    function open(obj)
      % opens the file; an open writer stays as it is
      if obj.Id ~= 0
        return;
      end
      if ~any(strcmp(obj.Profile, {'Motion JPEG AVI', 'Uncompressed AVI', 'Grayscale AVI', 'Indexed AVI', 'MPEG-4'}))
        error('Nelson:VideoWriter:profileUnavailable', 'The ''%s'' profile is not available on this platform.', obj.Profile);
      end
      obj.Id = nelson.graphics.internal.videoWriterOpen(fullfile(obj.Path, obj.Filename), ...
        obj.Profile, obj.FrameRate, obj.Values.Quality, obj.Values.Colormap);
      obj.Width = [];
      obj.Height = [];
      obj.FrameCount = 0;
    end

    function writeVideo(obj, frames)
      % writes a frame, an array of frames HxWxCxF or the structure getframe returns
      if obj.Id == 0
        error('Nelson:VideoWriter:notOpen', 'Call open before writeVideo: the video file is not open.');
      end
      if isstruct(frames)
        for k = 1:numel(frames)
          writeFrames(obj, frames(k).cdata, frames(k).colormap);
        end
      else
        writeFrames(obj, frames, []);
      end
    end

    function close(obj)
      % writes the headers and indexes; a closed writer stays as it is
      if obj.Id == 0
        return;
      end
      id = obj.Id;
      obj.Id = 0;
      nelson.graphics.internal.videoWriterClose(id);
      if obj.FrameCount == 0
        warning('Nelson:VideoWriter:noFrames', 'No frame was written: the video file may not be readable.');
      end
    end

    function delete(obj)
      if obj.Id ~= 0
        try
          nelson.graphics.internal.videoWriterClose(obj.Id);
        catch
        end
        obj.Id = 0;
      end
    end

    function varargout = get(obj, name)
      values = propertyValues(obj);
      if nargin < 2
        if nargout == 0
          disp(values);
        else
          varargout{1} = values;
        end
        return;
      end
      names = fieldnames(values);
      match = strcmpi(names, char(name));
      if ~any(match)
        error('Nelson:VideoWriter:unknownProperty', 'VideoWriter has no property ''%s''.', char(name));
      end
      varargout{1} = values.(names{match});
    end

    function varargout = set(obj, varargin)
      settable = settableProperties(obj);
      if nargin == 1
        value = struct();
        for k = 1:numel(settable)
          value.(settable{k}) = {};
        end
        if nargout == 0
          disp(value);
        else
          varargout{1} = value;
        end
        return;
      end
      if mod(numel(varargin), 2) ~= 0
        error('Nelson:VideoWriter:nameValuePairs', 'Properties must be given as name-value pairs.');
      end
      for k = 1:2:numel(varargin)
        match = strcmpi(settable, char(varargin{k}));
        if ~any(match)
          error('Nelson:VideoWriter:unknownProperty', 'VideoWriter has no property ''%s''.', char(varargin{k}));
        end
        obj.(settable{match}) = varargin{k + 1};
      end
    end

    function displayScalarObject(obj)
      general = {'Filename', 'Path', 'FileFormat', 'Duration'};
      video = {'ColorChannels', 'Height', 'Width', 'FrameCount', 'FrameRate', ...
        'VideoBitsPerPixel', 'VideoFormat', 'VideoCompressionMethod'};
      video = [video, profileProperties(obj.Profile)];
      fprintf('  VideoWriter\n\n    General Properties:\n\n');
      showProperties(obj, general);
      fprintf('\n    Video Properties:\n\n');
      showProperties(obj, video);
      fprintf('\n');
    end
  end
  methods (Static)
    function profiles = getProfiles()
      % the profiles: name, description, file extensions and default properties
      names = {'Archival', 'Motion JPEG 2000', 'Motion JPEG AVI', 'Grayscale AVI', ...
        'Indexed AVI', 'MPEG-4', 'Uncompressed AVI'};
      profiles = cellfun(@videoProfileInfo, names);
      if nargout == 0
        fprintf('  VideoWriter profiles:\n\n');
        [~, order] = sort(lower(names));
        for k = order
          fprintf('    %-17s %s\n', profiles(k).Name, profiles(k).Description);
        end
        fprintf('\n');
        clear profiles;
      end
    end
  end
  methods (Access = private)
    function value = profileValue(obj, name)
      if ~any(strcmp(name, profileProperties(obj.Profile)))
        error('Nelson:VideoWriter:unknownProperty', 'VideoWriter has no property ''%s''.', name);
      end
      value = obj.Values.(name);
    end

    function checkClosed(obj, name)
      if obj.Id ~= 0
        error('Nelson:VideoWriter:propertySetAfterOpen', '%s cannot change once the video file is open.', name);
      end
    end

    function writeFrames(obj, data, colormap)
      indexed = strcmp(obj.Profile, 'Indexed AVI');
      if indexed && ~isempty(colormap) && isempty(obj.Values.Colormap)
        obj.Values.Colormap = checkColormap(colormap);
      end
      if indexed
        colormap = obj.Values.Colormap;
      end
      frames = videoFrameData(data, obj.ColorChannels, indexed, colormap);
      if strcmp(obj.Profile, 'MPEG-4')
        frames = mpeg4Frames(obj, frames);
      end
      height = size(frames, 1);
      width = size(frames, 2);
      if ~isempty(obj.Width) && (width ~= obj.Width || height ~= obj.Height)
        error('Nelson:VideoWriter:frameSize', 'Frames must be %d pixels wide and %d high.', obj.Width, obj.Height);
      end
      if indexed
        nelson.graphics.internal.videoWriterWrite(obj.Id, frames, obj.Values.Colormap);
      else
        nelson.graphics.internal.videoWriterWrite(obj.Id, frames);
      end
      obj.Width = width;
      obj.Height = height;
      obj.FrameCount = obj.FrameCount + size(frames, 4);
    end

    function frames = mpeg4Frames(obj, frames)
      % H.264 frames have even sides: an odd side gets a black row or column
      height = size(frames, 1);
      width = size(frames, 2);
      if isempty(obj.Width)
        macroblocks = ceil(height / 16) * ceil(width / 16);
        if height < 33 || width < 33 || macroblocks > 36864 || obj.FrameRate > 172
          error('Nelson:VideoWriter:mpeg4Limits', 'MPEG-4 frames must be at least 33 pixels wide and high, at most 4096x2304 pixels in all, at a frame rate of at most 172 frames per second.');
        end
        if mod(height, 2) ~= 0 || mod(width, 2) ~= 0
          warning('Nelson:VideoWriter:mpeg4FramePadded', 'Frames of odd width or height get a black column or row: they are %dx%d in the file.', width + mod(width, 2), height + mod(height, 2));
        end
      end
      if mod(height, 2) ~= 0 || mod(width, 2) ~= 0
        frames(height + mod(height, 2), width + mod(width, 2), :, :) = 0;
      end
    end

    function values = propertyValues(obj)
      % the properties in the order get lists them, those of the profile included
      extra = profileProperties(obj.Profile);
      values = struct('Duration', obj.Duration, 'Filename', obj.Filename, 'Path', obj.Path, ...
        'FileFormat', obj.FileFormat, 'ColorChannels', obj.ColorChannels);
      values.Width = obj.Width;
      if any(strcmp(extra, 'Quality'))
        values.Quality = obj.Values.Quality;
      end
      values.VideoFormat = obj.VideoFormat;
      values.VideoBitsPerPixel = obj.VideoBitsPerPixel;
      if any(strcmp(extra, 'Colormap'))
        values.Colormap = obj.Values.Colormap;
      end
      values.Height = obj.Height;
      values.FrameRate = obj.FrameRate;
      if any(strcmp(extra, 'CompressionRatio'))
        values.CompressionRatio = obj.Values.CompressionRatio;
      end
      values.VideoCompressionMethod = obj.VideoCompressionMethod;
      values.FrameCount = obj.FrameCount;
      if any(strcmp(extra, 'LosslessCompression'))
        values.LosslessCompression = obj.Values.LosslessCompression;
        values.MJ2BitDepth = obj.Values.MJ2BitDepth;
      end
    end

    function names = settableProperties(obj)
      names = [{'FrameRate'}, profileProperties(obj.Profile)];
    end

    function showProperties(obj, names)
      values = propertyValues(obj);
      for k = 1:numel(names)
        fprintf('       %-26s%s\n', [names{k}, ':'], videoDisplayValue(values.(names{k})));
      end
    end
  end
end
%=============================================================================
function names = profileProperties(profile)
  switch profile
    case {'Motion JPEG AVI', 'MPEG-4'}
      names = {'Quality'};
    case 'Indexed AVI'
      names = {'Colormap'};
    case {'Archival', 'Motion JPEG 2000'}
      names = {'CompressionRatio', 'LosslessCompression', 'MJ2BitDepth'};
    otherwise
      names = {};
  end
end
%=============================================================================
function folder = absoluteFolder(folder)
  if isempty(folder)
    folder = pwd();
  elseif ~(startsWith(folder, filesep) || startsWith(folder, '/') || ...
      (numel(folder) > 1 && folder(2) == ':'))
    folder = fullfile(pwd(), folder);
  end
end
%=============================================================================
function map = checkColormap(map)
  if ~isnumeric(map) || ~isreal(map) || (~isempty(map) && (size(map, 2) ~= 3 || ...
      size(map, 1) > 256 || any(map(:) < 0) || any(map(:) > 1)))
    error('Nelson:VideoWriter:invalidColormap', 'Colormap must be a Px3 matrix of values from 0 to 1, with at most 256 rows.');
  end
  map = double(map);
end
%=============================================================================
