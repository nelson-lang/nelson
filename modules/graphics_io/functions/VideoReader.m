%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef (Sealed) VideoReader < handle & nelson.mixin.CustomDisplay
  % Reads the frames of an AVI file (Motion JPEG, uncompressed RGB, 8-bit gray or indexed) or of
  % an MPEG-4 file (H.264, with a codec of the system).
  properties (Dependent, SetAccess = private)
    Duration
  end
  properties (SetAccess = private)
    Name = ''
    Path = ''
    BitsPerPixel = []
    FrameRate = []
    Height = []
    NumFrames = 0
    VideoFormat = ''
    Width = []
  end
  properties
    Tag = ''
    UserData = []
  end
  properties (Dependent)
    CurrentTime
  end
  properties (Access = private, Hidden)
    Id = 0
    NextFrame = 1
    Colormap = []
    FileDuration = 0
  end
  methods
    function obj = VideoReader(filename, varargin)
      if nargin < 1
        error('Nelson:VideoReader:noFileName', 'A file name is required.');
      end
      if ~(ischar(filename) && isrow(filename)) && ~(isstring(filename) && isscalar(filename))
        error('Nelson:VideoReader:invalidFileName', 'File name must be a character vector or a string scalar.');
      end
      fullname = locateVideoFile(char(filename));
      info = nelson.graphics.internal.videoReaderOpen(fullname);
      obj.Id = info.Id;
      [folder, name, extension] = fileparts(fullname);
      obj.Name = [name, extension];
      obj.Path = folder;
      obj.Width = info.Width;
      obj.Height = info.Height;
      obj.FrameRate = info.FrameRate;
      obj.NumFrames = info.NumFrames;
      obj.FileDuration = info.Duration;
      obj.Colormap = info.Colormap;
      obj.BitsPerPixel = info.BitsPerPixel;
      obj.VideoFormat = info.VideoFormat;
      % a palette of gray levels gives a gray video
      if strcmp(info.VideoFormat, 'Indexed') && isequal(info.Colormap(:, 1), info.Colormap(:, 2), info.Colormap(:, 3))
        obj.VideoFormat = 'Grayscale';
      end
      if ~isempty(varargin)
        set(obj, varargin{:});
      end
    end

    function value = get.Duration(obj)
      value = obj.FileDuration;
    end

    function value = get.CurrentTime(obj)
      value = (obj.NextFrame - 1) / obj.FrameRate;
    end

    function set.CurrentTime(obj, value)
      if ~isnumeric(value) || ~isscalar(value) || ~isreal(value) || value < 0 || ...
          value > obj.Duration + eps(obj.Duration)
        error('Nelson:VideoReader:invalidCurrentTime', 'CurrentTime must be a time from 0 to the duration of the video.');
      end
      % the frame shown at that time is the next one read
      obj.NextFrame = floor(double(value) * obj.FrameRate + 1e-9) + 1;
    end

    function tf = hasFrame(obj)
      tf = obj.NextFrame <= obj.NumFrames;
    end

    function frame = readFrame(obj, native)
      % the next frame, then the current time moves to the frame after it
      if nargin > 1 && ~strcmpi(native, 'native')
        error('Nelson:VideoReader:invalidOutputFormat', 'The output format must be ''native''.');
      end
      if ~hasFrame(obj)
        error('Nelson:VideoReader:endOfFile', 'No frame is left to read.');
      end
      data = nelson.graphics.internal.videoReaderRead(obj.Id, obj.NextFrame, obj.NextFrame);
      obj.NextFrame = obj.NextFrame + 1;
      frame = outputFrames(obj, data, nargin > 1);
    end

    function frames = read(obj, varargin)
      % frames by index: one index, [first last] (last can be Inf), or all of them
      index = [1, Inf];
      native = false;
      for k = 1:numel(varargin)
        if ischar(varargin{k}) || isstring(varargin{k})
          if ~strcmpi(varargin{k}, 'native')
            error('Nelson:VideoReader:invalidOutputFormat', 'The output format must be ''native''.');
          end
          native = true;
        else
          index = varargin{k};
        end
      end
      if ~isnumeric(index) || isempty(index) || numel(index) > 2 || any(index < 1) || ...
          any(index ~= fix(index) & ~isinf(index))
        error('Nelson:VideoReader:invalidFrameIndex', 'Frame indices must be positive integers.');
      end
      if isscalar(index)
        index = [index, index];
      end
      index(isinf(index)) = obj.NumFrames;
      if index(2) > obj.NumFrames || index(1) > index(2)
        error('Nelson:VideoReader:frameOutOfRange', 'Frame index is out of range.');
      end
      data = nelson.graphics.internal.videoReaderRead(obj.Id, index(1), index(2));
      frames = outputFrames(obj, data, native);
    end

    function varargout = get(obj, name)
      names = {'Duration', 'Name', 'Path', 'BitsPerPixel', 'FrameRate', 'Height', 'NumFrames', ...
        'VideoFormat', 'Width', 'Tag', 'UserData', 'CurrentTime'};
      if nargin < 2
        values = struct();
        for k = 1:numel(names)
          values.(names{k}) = obj.(names{k});
        end
        if nargout == 0
          disp(values);
        else
          varargout{1} = values;
        end
        return;
      end
      match = strcmpi(names, char(name));
      if ~any(match)
        error('Nelson:VideoReader:unknownProperty', 'VideoReader has no property ''%s''.', char(name));
      end
      varargout{1} = obj.(names{match});
    end

    function varargout = set(obj, varargin)
      names = {'Tag', 'UserData', 'CurrentTime'};
      if nargin == 1
        values = struct('Tag', {{}}, 'UserData', {{}}, 'CurrentTime', {{}});
        if nargout == 0
          disp(values);
        else
          varargout{1} = values;
        end
        return;
      end
      if mod(numel(varargin), 2) ~= 0
        error('Nelson:VideoReader:nameValuePairs', 'Options must be given as name-value pairs.');
      end
      for k = 1:2:numel(varargin)
        match = strcmpi(names, char(varargin{k}));
        if ~any(match)
          error('Nelson:VideoReader:notSettable', 'VideoReader has no settable property ''%s''.', char(varargin{k}));
        end
        obj.(names{match}) = varargin{k + 1};
      end
    end

    function delete(obj)
      if obj.Id ~= 0
        nelson.graphics.internal.videoReaderClose(obj.Id);
        obj.Id = 0;
      end
    end

    function displayScalarObject(obj)
      fprintf('  VideoReader with properties:\n\n   General Properties:\n');
      showProperties(obj, {'Name', 'Path', 'Duration', 'CurrentTime', 'NumFrames'});
      fprintf('\n   Video Properties:\n');
      showProperties(obj, {'Width', 'Height', 'FrameRate', 'BitsPerPixel', 'VideoFormat'});
      fprintf('\n');
    end
  end
  methods (Static)
    function formats = getFileFormats()
      % the video file formats VideoReader reads
      formats = struct('Extension', {'avi'}, 'Description', {'AVI File'});
      if nelson.graphics.internal.videoCodecAvailable('decoder')
        formats = [formats, struct('Extension', {'m4v', 'mp4'}, 'Description', {'MPEG-4 Video', 'MPEG-4'})];
      end
      if nargout == 0
        fprintf('Video file formats:\n');
        for k = 1:numel(formats)
          fprintf('    .%s - %s\n', formats(k).Extension, formats(k).Description);
        end
        fprintf('\n');
        clear formats;
      end
    end
  end
  methods (Access = private)
    function frames = outputFrames(obj, data, native)
      % 8-bit frames: indices and colormap when native, else gray levels or RGB colors
      if obj.BitsPerPixel ~= 8
        frames = data;
        return;
      end
      lut = uint8(round(obj.Colormap * 255));
      if native
        frames = struct('cdata', {}, 'colormap', {});
        for k = 1:size(data, 4)
          frames(k).cdata = data(:, :, 1, k);
          frames(k).colormap = obj.Colormap;
        end
        return;
      end
      index = double(data) + 1;
      if strcmp(obj.VideoFormat, 'Grayscale')
        frames = reshape(lut(index, 1), size(data));
      else
        frames = cat(3, reshape(lut(index, 1), size(data)), reshape(lut(index, 2), size(data)), ...
          reshape(lut(index, 3), size(data)));
        frames = reshape(frames, size(data, 1), size(data, 2), 3, []);
      end
      if size(frames, 4) == 1
        frames = frames(:, :, :, 1);
      end
    end

    function showProperties(obj, names)
      for k = 1:numel(names)
        fprintf('    %12s: %s\n', names{k}, videoDisplayValue(obj.(names{k})));
      end
    end
  end
end
%=============================================================================
function fullname = locateVideoFile(name)
  % the file as given, from the current folder, or found on the path
  fullname = '';
  if isfile(name)
    fullname = name;
    if ~(startsWith(name, '/') || startsWith(name, '\') || (numel(name) > 1 && name(2) == ':'))
      fullname = fullfile(pwd(), name);
    end
  else
    found = which(name);
    if ~isempty(found) && isfile(found)
      fullname = found;
    end
  end
  if isempty(fullname)
    error('Nelson:VideoReader:fileNotFound', 'Video file not found: %s', name);
  end
end
%=============================================================================
