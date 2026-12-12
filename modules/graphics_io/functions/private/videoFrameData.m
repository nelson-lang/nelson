%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function frames = videoFrameData(data, channels, indexed, colormap)
  % the frames given to writeVideo as a uint8 HxWxCxF array, C being the channels of the
  % profile; values of class single or double go from 0 to 1, or are 1-based indices
  if isempty(data)
    error('Nelson:VideoWriter:emptyFrame', 'Frames cannot be empty.');
  end
  if ~isa(data, 'uint8') && ~isa(data, 'single') && ~isa(data, 'double')
    error('Nelson:VideoWriter:invalidFrameClass', 'Frames must be of class uint8, single or double.');
  end
  if ~isreal(data) || ndims(data) > 4
    error('Nelson:VideoWriter:invalidFrameChannels', 'Frames must be an HxWxCxF array.');
  end
  bands = size(data, 3);
  if ~indexed && channels == 3 && bands == 1 && ~isempty(colormap)
    data = indexedColors(data, colormap);
    bands = 3;
  end
  if channels == 1 && bands ~= 1
    error('Nelson:VideoWriter:singleChannelFrames', 'Grayscale and Indexed AVI frames have one channel: give an HxWx1xF array.');
  end
  if channels == 3 && bands ~= 3
    if bands ~= 1
      error('Nelson:VideoWriter:invalidFrameChannels', 'Frames must be an HxWxCxF array.');
    end
    data = repmat(data, [1, 1, 3, 1]);
  end
  if indexed
    if isempty(colormap)
      error('Nelson:VideoWriter:colormapRequired', 'An Indexed AVI file needs a Colormap.');
    end
    if ~isa(data, 'uint8')
      data = data - 1;
    end
    frames = uint8(data);
    return;
  end
  if ~isa(data, 'uint8')
    if any(data(:) < 0) || any(data(:) > 1)
      error('Nelson:VideoWriter:frameRange', 'Frames of class single or double must have values from 0 to 1.');
    end
    data = round(double(data) * 255);
  end
  frames = uint8(data);
end
%=============================================================================
function data = indexedColors(data, colormap)
  % colormap indices (0-based in uint8, 1-based otherwise) to RGB colors from 0 to 1
  index = double(data);
  if isa(data, 'uint8')
    index = index + 1;
  end
  index = min(max(round(index), 1), size(colormap, 1));
  sz = size(data);
  sz(3) = 1;
  data = cat(3, reshape(colormap(index, 1), sz), reshape(colormap(index, 2), sz), ...
    reshape(colormap(index, 3), sz));
end
%=============================================================================
