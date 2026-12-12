%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function alpha(varargin)
  % no output: refused before the arguments are read
  if nargout > 0
    error('Nelson:tooManyOutputs', 'Too many output arguments.');
  end
  narginchk(1, 2);
  args = convertStringToCharArgs(varargin);
  if numel(args) == 1
    targets = alphaTargets(gca());
    value = args{1};
  else
    handles = args{1};
    if isempty(handles) || ~all(isgraphics(handles(:)))
      error('Nelson:alpha:invalidHandle', 'First argument must be valid graphics objects.');
    end
    targets = alphaTargets(handles);
    value = args{2};
  end
  if ischar(value)
    value = lower(value);
    if ~any(strcmp(value, {'flat', 'interp', 'texture', 'opaque', 'clear', 'scaled', ...
          'direct', 'none', 'x', 'y', 'z', 'color', 'rand'}))
      error('Nelson:alpha:invalidValue', 'Unknown transparency value: ''%s''.', value);
    end
  elseif ~(isnumeric(value) || islogical(value))
    error('Nelson:alpha:invalidValue', 'Transparency must be a number, an array or a keyword.');
  end
  applied = false;
  for k = 1:numel(targets)
    applied = alphaApply(targets(k), value) || applied;
  end
  if ~applied
    warning('Nelson:alpha:unrecognizedObject', ...
      'Transparency applies only to surface, patch and image objects.');
  end
end
%=============================================================================
function targets = alphaTargets(handles)
  % an axes stands for the surfaces, patches and images it holds
  targets = [];
  handles = handles(:);
  for k = 1:numel(handles)
    h = handles(k);
    if isgraphics(h, 'axes') || isgraphics(h, 'polaraxes')
      found = findobj(h, 'Type', 'surface', '-or', 'Type', 'patch', '-or', 'Type', 'image');
      targets = [targets; found(:)];
    else
      targets = [targets; h];
    end
  end
end
%=============================================================================
function applied = alphaApply(h, value)
  if isgraphics(h, 'surface')
    applied = alphaApplySurface(h, value);
  elseif isgraphics(h, 'patch')
    applied = alphaApplyPatch(h, value);
  elseif isgraphics(h, 'image')
    applied = alphaApplyImage(h, value);
  else
    applied = false;
  end
end
%=============================================================================
function applied = alphaApplySurface(h, value)
  applied = true;
  if ~ischar(value)
    if isscalar(value)
      h.FaceAlpha = double(value);
      return
    end
    alphaSetSurfaceData(h, value);
    return
  end
  switch value
    case {'flat', 'interp'}
      if ~isequal(size(h.AlphaData), size(h.ZData))
        h.AlphaData = h.ZData;
      end
      h.FaceAlpha = value;
    case 'texture'
      h.FaceAlpha = 'texturemap';
    case 'opaque'
      h.FaceAlpha = 1;
    case 'clear'
      h.FaceAlpha = 0;
    case {'scaled', 'direct', 'none'}
      h.AlphaDataMapping = value;
    case 'x'
      alphaSetSurfaceData(h, alphaSurfaceGrid(h.XData, size(h.ZData), 2));
    case 'y'
      alphaSetSurfaceData(h, alphaSurfaceGrid(h.YData, size(h.ZData), 1));
    case 'z'
      alphaSetSurfaceData(h, h.ZData);
    case 'color'
      alphaSetSurfaceData(h, alphaPlane(h.CData));
    case 'rand'
      alphaSetSurfaceData(h, rand(size(h.ZData)));
  end
end
%=============================================================================
function alphaSetSurfaceData(h, data)
  % data given per vertex turns a uniform transparency into a flat one
  h.AlphaData = data;
  if isnumeric(h.FaceAlpha)
    h.FaceAlpha = 'flat';
  end
end
%=============================================================================
function grid = alphaSurfaceGrid(data, gridSize, dimension)
  if isvector(data) && ~isequal(size(data), gridSize)
    if dimension == 2
      grid = repmat(data(:)', gridSize(1), 1);
    else
      grid = repmat(data(:), 1, gridSize(2));
    end
  else
    grid = data;
  end
end
%=============================================================================
function applied = alphaApplyPatch(h, value)
  applied = true;
  if ~ischar(value)
    if isscalar(value)
      h.FaceAlpha = double(value);
      return
    end
    alphaSetPatchData(h, value);
    return
  end
  vertices = h.Vertices;
  switch value
    case {'flat', 'interp'}
      h.FaceAlpha = value;
    case 'texture'
      applied = false;
    case 'opaque'
      h.FaceAlpha = 1;
    case 'clear'
      h.FaceAlpha = 0;
    case {'scaled', 'direct', 'none'}
      h.AlphaDataMapping = value;
    case {'x', 'y', 'z'}
      column = find(strcmp(value, {'x', 'y', 'z'}));
      if size(vertices, 2) >= column
        alphaSetPatchData(h, vertices(:, column));
      else
        alphaSetPatchData(h, zeros(size(vertices, 1), 1));
      end
    case 'color'
      alphaSetPatchData(h, alphaVertexColors(h.FaceVertexCData));
    case 'rand'
      alphaSetPatchData(h, rand(size(vertices, 1), 1));
  end
end
%=============================================================================
function alphaSetPatchData(h, data)
  h.FaceVertexAlphaData = data;
  h.FaceAlpha = 'flat';
end
%=============================================================================
function applied = alphaApplyImage(h, value)
  applied = true;
  if ~ischar(value)
    h.AlphaData = value;
    return
  end
  switch value
    case 'flat'
    case {'interp', 'texture'}
      applied = false;
    case 'opaque'
      h.AlphaData = 1;
    case 'clear'
      h.AlphaData = 0;
    case {'scaled', 'direct', 'none'}
      h.AlphaDataMapping = value;
    case {'x', 'y', 'z', 'color'}
      h.AlphaData = alphaPlane(h.CData);
    case 'rand'
      h.AlphaData = rand(size(h.CData, 1), size(h.CData, 2));
  end
end
%=============================================================================
function data = alphaPlane(data)
  % true colors give one value per element: the mean of the channels
  data = double(data);
  if ndims(data) == 3
    data = mean(data, 3);
  end
end
%=============================================================================
function data = alphaVertexColors(data)
  data = double(data);
  if size(data, 2) == 3
    data = mean(data, 2);
  end
end
%=============================================================================
