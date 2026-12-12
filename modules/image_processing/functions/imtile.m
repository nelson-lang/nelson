%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function out = imtile(varargin)
  % out = imtile(I), imtile(images), imtile(filenames), imtile(X, map), imtile(..., Name, Value)
  narginchk(1, Inf);
  nargoutchk(0, 1);
  [frames, args] = tileFrames(varargin);
  options = tileOptions(args, numel(frames));
  if ~isempty(options.Frames)
    frames = frames(options.Frames);
  end
  frames = commonClassAndColor(frames, options.BackgroundColor);
  thumbnail = options.ThumbnailSize;
  if isempty(thumbnail)
    thumbnail = [size(frames{1}, 1), size(frames{1}, 2)];
  end
  grid = tileGrid(options.GridSize, numel(frames), thumbnail);
  border = options.BorderSize;
  cellSize = thumbnail + 2 * border;
  channels = size(frames{1}, 3);
  out = backgroundCanvas(grid .* cellSize, channels, frames{1}, options.BackgroundColor);
  for k = 1:min(numel(frames), prod(grid))
    tile = fitThumbnail(frames{k}, thumbnail, options.ThumbnailInterpolation);
    row = floor((k - 1) / grid(2));
    column = mod(k - 1, grid(2));
    offset = floor((thumbnail - [size(tile, 1), size(tile, 2)]) / 2);
    top = row * cellSize(1) + border(1) + offset(1);
    left = column * cellSize(2) + border(2) + offset(2);
    out(top + (1:size(tile, 1)), left + (1:size(tile, 2)), :) = tile;
  end
end
%=============================================================================
function [frames, args] = tileFrames(args)
  % the images as a cell array of M-by-N or M-by-N-by-3 arrays
  value = args{1};
  args(1) = [];
  if isImageList(value)
    frames = imagesFromList(value);
  elseif isnumeric(value) || islogical(value)
    frames = imagesFromArray(value);
    if ~isempty(args) && isColormap(args{1})
      map = args{1};
      args(1) = [];
      frames = cellfun(@(f) ind2rgb(f, map), frames, 'UniformOutput', false);
    end
  else
    frames = {};
  end
  if isempty(frames)
    invalidImages();
  end
end
%=============================================================================
function tf = isImageList(value)
  % a cell array, or file names
  tf = iscell(value) || isstring(value) || (ischar(value) && ~isempty(value) && ~isOptionName(value));
end
%=============================================================================
function tf = isColormap(value)
  tf = isnumeric(value) && ismatrix(value) && size(value, 2) == 3 && ~isempty(value);
end
%=============================================================================
function invalidImages()
  msg = 'Images must be numeric or logical arrays, a cell array of images or file names.';
  error('Nelson:imtile:invalidImages', msg);
end
%=============================================================================
function tf = isOptionName(value)
  names = {'gridsize', 'frames', 'thumbnailsize', 'thumbnailinterpolation', 'bordersize', 'backgroundcolor'};
  tf = any(strcmpi(value, names));
end
%=============================================================================
function frames = imagesFromList(value)
  if ~iscell(value)
    value = cellstr(value);
  end
  frames = cellfun(@listedImage, value(:)', 'UniformOutput', false);
end
%=============================================================================
function item = listedImage(item)
  % a file name is read, an indexed file turned to RGB
  if ischar(item) || isstring(item)
    [item, map] = imread(char(item));
    if ~isempty(map)
      item = ind2rgb(item, map);
    end
  end
  if ~(isnumeric(item) || islogical(item)) || ndims(item) > 3 || ~any(size(item, 3) == [1, 3])
    invalidImages();
  end
end
%=============================================================================
function frames = imagesFromArray(value)
  % M-by-N-by-1-by-K or M-by-N-by-3-by-K; an M-by-N-by-K array is K gray frames
  if ndims(value) == 3 && size(value, 3) ~= 3
    value = reshape(value, size(value, 1), size(value, 2), 1, []);
  end
  count = size(value, 4);
  frames = cell(1, count);
  for k = 1:count
    frames{k} = value(:, :, :, k);
  end
end
%=============================================================================
function options = tileOptions(args, count)
  options = struct('GridSize', [], 'Frames', [], 'ThumbnailSize', [], ...
    'ThumbnailInterpolation', 'bicubic', 'BorderSize', [0, 0], 'BackgroundColor', [0, 0, 0]);
  if mod(numel(args), 2) ~= 0
    error('Nelson:imtile:invalidOption', 'Name-value arguments must come in pairs.');
  end
  for k = 1:2:numel(args)
    options = applyOption(options, optionName(args{k}), args{k + 1}, count);
  end
end
%=============================================================================
function name = optionName(name)
  if ~(ischar(name) || (isstring(name) && isscalar(name))) || ~isOptionName(char(name))
    msg = ['Unknown option. Expected GridSize, Frames, ThumbnailSize, ', ...
      'ThumbnailInterpolation, BorderSize or BackgroundColor.'];
    error('Nelson:imtile:invalidOption', msg);
  end
  name = lower(char(name));
end
%=============================================================================
function options = applyOption(options, name, value, count)
  switch name
    case 'gridsize'
      options.GridSize = checkedPair(value, 'GridSize', true);
    case 'frames'
      options.Frames = checkedFrames(value, count);
    case 'thumbnailsize'
      options.ThumbnailSize = [];
      if ~isempty(value)
        options.ThumbnailSize = checkedPair(value, 'ThumbnailSize', false);
      end
    case 'thumbnailinterpolation'
      options.ThumbnailInterpolation = char(value);
    case 'bordersize'
      options.BorderSize = checkedBorder(value);
    otherwise
      options.BackgroundColor = colorTriplet(value);
  end
end
%=============================================================================
function value = checkedPair(value, name, allowNaN)
  value = double(value(:)');
  if numel(value) ~= 2
    error('Nelson:imtile:invalidSize', '%s must have two elements.', name);
  end
  known = value(~isnan(value));
  if (~allowNaN && any(isnan(value))) || all(isnan(value)) || any(known < 1) || any(known ~= fix(known))
    error('Nelson:imtile:invalidSizeValues', '%s must hold positive integers.', name);
  end
end
%=============================================================================
function value = checkedBorder(value)
  value = double(value(:)');
  if isscalar(value)
    value = [value, value];
  end
  if numel(value) ~= 2 || any(value < 0) || any(value ~= fix(value))
    error('Nelson:imtile:invalidBorder', 'BorderSize must be one or two nonnegative integers.');
  end
end
%=============================================================================
function value = checkedFrames(value, count)
  if islogical(value)
    value = find(value);
  end
  value = double(value(:)');
  if isempty(value) || any(value < 1) || any(value > count) || any(value ~= fix(value))
    error('Nelson:imtile:invalidFrames', 'Frames must be indices from 1 to the number of images.');
  end
end
%=============================================================================
function rgb = colorTriplet(value)
  if ischar(value) || isstring(value)
    rgb = namedColor(lower(char(value)));
  else
    rgb = double(value(:)');
    if numel(rgb) ~= 3 || any(rgb < 0 | rgb > 1)
      error('Nelson:imtile:invalidColor', 'BackgroundColor must be a color name or an RGB triplet.');
    end
  end
end
%=============================================================================
function rgb = namedColor(name)
  names = {'red', 'green', 'blue', 'cyan', 'magenta', 'yellow', 'black', 'white'};
  short = {'r', 'g', 'b', 'c', 'm', 'y', 'k', 'w'};
  values = [1 0 0; 0 1 0; 0 0 1; 0 1 1; 1 0 1; 1 1 0; 0 0 0; 1 1 1];
  index = find(strcmp(name, names) | strcmp(name, short), 1);
  if isempty(index)
    error('Nelson:imtile:invalidColor', 'BackgroundColor must be a color name or an RGB triplet.');
  end
  rgb = values(index, :);
end
%=============================================================================
function grid = tileGrid(grid, count, thumbnail)
  % columns from the count and the shape of a thumbnail, so that the tiling is near square
  if isempty(grid)
    columns = ceil(sqrt(count * thumbnail(1) / thumbnail(2)));
    grid = [ceil(count / columns), columns];
  elseif isnan(grid(1))
    grid(1) = ceil(count / grid(2));
  elseif isnan(grid(2))
    grid(2) = ceil(count / grid(1));
  end
end
%=============================================================================
function frames = commonClassAndColor(frames, background)
  % one class for all, logical as double; one color image or a background other than black
  % makes all RGB
  if any(cellfun(@islogical, frames))
    frames = cellfun(@double, frames, 'UniformOutput', false);
  end
  target = class(frames{1});
  needsRgb = any(cellfun(@(f) size(f, 3) == 3, frames)) || any(background ~= 0);
  for k = 1:numel(frames)
    frame = frames{k};
    if ~strcmp(class(frame), target)
      frame = convertImageClass(frame, target);
    end
    if needsRgb && size(frame, 3) == 1
      frame = repmat(frame, [1, 1, 3]);
    end
    frames{k} = frame;
  end
end
%=============================================================================
function frame = convertImageClass(frame, target)
  switch target
    case 'uint8'
      frame = im2uint8(frame);
    case 'uint16'
      frame = im2uint16(frame);
    case 'single'
      frame = im2single(frame);
    otherwise
      frame = cast(im2double(frame), target);
  end
end
%=============================================================================
function canvas = backgroundCanvas(dims, channels, sample, background)
  if isinteger(sample)
    level = round(double(intmax(class(sample))) * background);
  else
    level = background;
  end
  canvas = zeros(dims(1), dims(2), channels, class(sample));
  for c = 1:channels
    if level(c) ~= 0
      canvas(:, :, c) = level(c);
    end
  end
end
%=============================================================================
function tile = fitThumbnail(frame, thumbnail, method)
  % the largest size with the shape of the image that fits the thumbnail
  dims = [size(frame, 1), size(frame, 2)];
  if isequal(dims, thumbnail)
    tile = frame;
    return
  end
  % the size rounds up, within the thumbnail
  target = min(ceil(dims * min(thumbnail ./ dims) - 1e-10), thumbnail);
  tile = imresize(frame, max(target, 1), method);
end
%=============================================================================
