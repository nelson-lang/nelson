%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = patch(varargin)
  % h = patch(X, Y, C)
  % h = patch(X, Y, Z, C)
  % h = patch(ax, X, Y, C)
  % h = patch(ax, X, Y, Z, C)

  nargoutchk(0, 1);

  inputArguments = convertStringToCharArgs(varargin);
  inputArguments = expandPatchStructArgument(inputArguments);
  [inputArguments, typedAxes] = typedPatchData(inputArguments);
  [h, isFastPatch] = renderPatchFast(inputArguments);
  if ~isFastPatch
    [h, isFastPatch] = renderPatchPropertyFast(inputArguments);
  end
  if isFastPatch
    applyTypedAxes(h(1), typedAxes);
    if (nargout > 0)
      varargout{1} = h;
    else
      varargout = {};
    end
    return
  end

  args = parsePatchArguments(inputArguments);
  h = renderPatch(args);
  applyTypedAxes(h(1), typedAxes);

  if (nargout > 0)
    varargout{1} = h;
  else
    varargout = {};
  end
end
%=============================================================================
% X and Y given as datetime, duration or categorical values are drawn as numbers.
function [inputArguments, typedAxes] = typedPatchData(inputArguments)
  typedAxes = [];
  first = 1;
  parent = [];
  if ~isempty(inputArguments) && isscalar(inputArguments{1}) && isgraphics(inputArguments{1})
    parent = inputArguments{1};
    first = 2;
  end
  if numel(inputArguments) < first + 1
    return
  end
  data = inputArguments(first:first + 1);
  if all(cellfun(@(v) isnumeric(v) || islogical(v) || ischar(v) || isstruct(v), data))
    return
  end
  [inputArguments(first:first + 1), typedAxes] = typedAxisInputs(parent, data, {'x', 'y'});
end
%=============================================================================
function [h, isFastPatch] = renderPatchFast(inputArguments)
  h = [];
  isFastPatch = false;
  if isempty(inputArguments)
    return
  end
  if length(inputArguments) == 1 && isstruct(inputArguments{1})
    return
  end
  parent = [];
  if isscalar(inputArguments{1}) && (isgraphics(inputArguments{1}, 'axes') || isgraphics(inputArguments{1}, 'hggroup') || isgraphics(inputArguments{1}, 'hgtransform'))
    parent = inputArguments{1};
    inputArguments = inputArguments(2:end);
  end
  if length(inputArguments) < 3
    return
  end
  if ~isnumeric(inputArguments{1}) || ~isnumeric(inputArguments{2})
    return
  end
  if ndims(inputArguments{1}) > 2 || ndims(inputArguments{2}) > 2
    return
  end
  [dataCount, propertyStart] = fastPatchDataCount(inputArguments);
  if dataCount == 0
    return
  end
  for k = 1:dataCount
    if isnumeric(inputArguments{k}) && ndims(inputArguments{k}) > 2
      return
    end
  end
  if hasFastPatchDataOverride(inputArguments, propertyStart)
    return
  end
  if ~isempty(parent)
    inputArguments = [inputArguments, {'Parent', parent}];
  end
  h = nelson.graphics.internal.patch(inputArguments{:});
  isFastPatch = true;
end
%=============================================================================
function [h, isFastPatch] = renderPatchPropertyFast(inputArguments)
  h = [];
  isFastPatch = false;
  if isempty(inputArguments)
    return
  end
  if length(inputArguments) == 1 && isstruct(inputArguments{1})
    return
  end
  parent = [];
  if isscalar(inputArguments{1}) && (isgraphics(inputArguments{1}, 'axes') || isgraphics(inputArguments{1}, 'hggroup') || isgraphics(inputArguments{1}, 'hgtransform'))
    parent = inputArguments{1};
    inputArguments = inputArguments(2:end);
  end
  if isempty(inputArguments) || rem(length(inputArguments), 2) ~= 0
    return
  end
  for k = 1:2:length(inputArguments)
    if ~isFastPatchPropertyPairName(inputArguments{k})
      return
    end
  end
  if ~hasPatchProperty(inputArguments, 'Faces') || ~hasPatchProperty(inputArguments, 'Vertices')
    return
  end
  if ~isDirectPatchPropertyData(inputArguments)
    return
  end
  if ~isempty(parent) && ~hasPatchProperty(inputArguments, 'Parent')
    inputArguments = [{'Parent', parent}, inputArguments];
  end
  h = nelson.graphics.internal.patch(inputArguments{:});
  isFastPatch = true;
end
%=============================================================================
function tf = isFastPatchPropertyPairName(value)
  if ~ischar(value)
    tf = false;
    return
  end
  persistent propertyNames
  if isempty(propertyNames)
    propertyNames = {'alignvertexcenters', 'alphadatamapping', 'ambientstrength', ...
      'annotation', 'backfacelighting', 'beingdeleted', 'busyaction', ...
      'buttondownfcn', 'children', 'clipping', 'contextmenu', 'createfcn', ...
      'cdatamapping', 'cdata', 'deletefcn', 'diffusestrength', 'displayname', ...
      'edgealpha', 'edgecolor', 'edgelighting', 'facelighting', 'facealpha', ...
      'facecolor', 'faces', 'facevertexalphadata', 'facevertexcdata', ...
      'handlevisibility', 'hittest', 'interruptible', 'linestyle', 'linewidth', ...
      'linejoin', 'marker', 'markeredgealpha', 'markeredgecolor', 'markerfacealpha', ...
      'markerfacecolor', 'markersize', 'parent', 'pickableparts', 'selected', ...
      'selectionhighlight', 'seriesindex', 'specularcolorreflectance', ...
      'specularexponent', 'specularstrength', 'tag', 'type', 'userdata', ...
      'vertices', 'visible', 'xdata', 'ydata', 'zdata'};
  end
  tf = any(strcmpi(value, propertyNames));
end
%=============================================================================
function tf = isDirectPatchPropertyData(propertiesList)
  tf = true;
  faces = getPatchPropertyValue(propertiesList, 'Faces');
  vertices = getPatchPropertyValue(propertiesList, 'Vertices');
  if ~isnumeric(faces) || ~isnumeric(vertices) || size(vertices, 2) ~= 3
    tf = false;
    return
  end
  cdata = getPatchPropertyValue(propertiesList, 'FaceVertexCData');
  if isempty(cdata) || ~isnumeric(cdata)
    return
  end
  faceColor = getPatchPropertyValue(propertiesList, 'FaceColor');
  if isempty(faceColor) || isnumeric(faceColor)
    return
  end
  if strcmpi(faceColor, 'flat')
    tf = ismatrix(cdata) && size(cdata, 2) == 3 && size(cdata, 1) == size(faces, 1);
    return
  end
  if strcmpi(faceColor, 'interp')
    % The renderer maps per-vertex colour data directly: an Nx3 RGB matrix or
    % an Nx1 scalar column (one value per vertex) mapped through the colormap.
    % Both need one row per vertex.
    tf = ismatrix(cdata) && (size(cdata, 2) == 3 || size(cdata, 2) == 1) ...
      && size(cdata, 1) == size(vertices, 1);
  end
end
%=============================================================================
function value = getPatchPropertyValue(propertiesList, name)
  value = [];
  for k = 1:2:length(propertiesList)
    if ischar(propertiesList{k}) && strcmpi(propertiesList{k}, name)
      value = propertiesList{k + 1};
      return
    end
  end
end
%=============================================================================
function [dataCount, propertyStart] = fastPatchDataCount(inputArguments)
  dataCount = 0;
  propertyStart = length(inputArguments) + 1;
  nbInputArguments = length(inputArguments);
  if nbInputArguments < 3
    return
  end
  zFollows = nbInputArguments >= 4 && isnumeric(inputArguments{3}) && ~isFastPatchPropertyName(inputArguments{4});
  if ~zFollows && isFastFaceColorSpec(inputArguments{3})
    dataCount = 2;
    propertyStart = 4;
    return
  end
  if isFastPatchPropertyName(inputArguments{3})
    return
  end
  if nbInputArguments == 3
    dataCount = 3;
    return
  end
  if isFastFaceColorSpec(inputArguments{4})
    dataCount = 3;
    propertyStart = 5;
    return
  end
  if isFastPatchPropertyName(inputArguments{4})
    dataCount = 3;
    propertyStart = 4;
    return
  end
  dataCount = 4;
  propertyStart = 5;
end
%=============================================================================
function tf = hasFastPatchDataOverride(inputArguments, propertyStart)
  tf = true;
  if propertyStart > length(inputArguments)
    tf = false;
    return
  end
  if rem(length(inputArguments) - propertyStart + 1, 2) ~= 0
    return
  end
  for k = propertyStart:2:length(inputArguments)
    if ~isFastPatchPropertyName(inputArguments{k})
      return
    end
    name = lower(inputArguments{k});
    if any(strcmp(name, {'parent', 'xdata', 'ydata', 'zdata', 'cdata', 'faces', 'vertices', 'facevertexcdata'}))
      return
    end
  end
  tf = false;
end
%=============================================================================
function tf = isFastFaceColorSpec(value)
  tf = (ischar(value) && ~isFastPatchPropertyName(value)) ...
    || (isnumeric(value) && isequal(size(value), [1 3]));
end
%=============================================================================
function tf = isFastPatchPropertyName(value)
  if ~ischar(value)
    tf = false;
    return
  end
  persistent propertyNames
  if isempty(propertyNames)
    propertyNames = {'alignvertexcenters', 'alphadatamapping', 'ambientstrength', ...
      'annotation', 'backfacelighting', 'beingdeleted', 'busyaction', ...
      'buttondownfcn', 'children', 'clipping', 'contextmenu', 'createfcn', ...
      'cdatamapping', 'deletefcn', 'diffusestrength', 'displayname', 'edgealpha', ...
      'edgecolor', 'edgelighting', 'facelighting', 'facealpha', 'facecolor', ...
      'handlevisibility', 'hittest', 'interruptible', 'linestyle', 'linewidth', ...
      'linejoin', 'marker', 'markeredgealpha', 'markeredgecolor', 'markerfacealpha', ...
      'markerfacecolor', 'markersize', 'pickableparts', 'selected', ...
      'selectionhighlight', 'seriesindex', 'specularcolorreflectance', ...
      'specularexponent', 'specularstrength', 'tag', 'type', 'userdata', 'visible'};
  end
  tf = any(strcmpi(value, propertyNames));
end
%=============================================================================
function h = renderPatch(args)
  % Indexed color data stays indexed: the renderer maps it through the colormap
  % and CLim when drawing, so the automatic CLim follows the data.
  h = nelson.graphics.internal.patch(args{:});
end
%=============================================================================
function args = expandPatchStructArgument(args)
  % patch(S, Name, Value, ...) and patch(ax, S, Name, Value, ...): expand a
  % faces/vertices struct (e.g. from surf2patch) into Name/Value pairs so the
  % trailing properties are honoured. A lone struct argument is left for the
  % downstream struct handling.
  structIndex = 0;
  if ~isempty(args) && isstruct(args{1})
    structIndex = 1;
  elseif numel(args) >= 2 && isscalar(args{1}) && isgraphics(args{1}) && isstruct(args{2})
    structIndex = 2;
  end
  if structIndex == 0 || numel(args) == structIndex
    return
  end
  st = args{structIndex};
  structArgs = reshape([fieldnames(st)'; struct2cell(st)'], 1, []);
  args = [args(1:structIndex - 1), structArgs, args(structIndex + 1:end)];
end
%=============================================================================
function args = parsePatchArguments(inputArguments)
  if length(inputArguments) == 1
    % patch(S)
    if isstruct(inputArguments{1})
      S = inputArguments{1};
      inputArguments = reshape([fieldnames(S)'; struct2cell(S)'], 1, []);
    else
      error('Nelson:patch:structTypeExpected', 'struct type expected.');
    end
  end

  ax = [];
  if (length(inputArguments) > 0 && isscalar(inputArguments{1}) && (isgraphics(inputArguments{1}, 'axes') || isgraphics(inputArguments{1}, 'hggroup') || isgraphics(inputArguments{1}, 'hgtransform')))
    ax = inputArguments{1};
    inputArguments = inputArguments(2:end);
  end

  nbInputArguments = length(inputArguments);
  if nbInputArguments == 0
    inputArguments = {'XData', [0; 1; 0], 'YData', [1; 1; 0]};
    nbInputArguments = length(inputArguments);
  end
  explicitFaceColor = [];

  propertyStart = nbInputArguments + 1;
  for k = 1:nbInputArguments
    if isPatchPropertyName(inputArguments{k})
      propertyStart = k;
      break
    end
  end
  propertiesList = inputArguments(propertyStart:end);
  inputArguments = inputArguments(1:propertyStart - 1);
  propertiesList = graphicsCanonicalPropertyNames(propertiesList, 'patch');
  propertiesList = graphicsCollapseRepeatedProperties(propertiesList);

  if ~hasPatchProperty(propertiesList, 'FaceColor')
    if length(inputArguments) == 3 && isFaceColorSpec(inputArguments{3})
      explicitFaceColor = parseFaceColor(inputArguments{3});
      inputArguments = inputArguments(1:2);
    elseif length(inputArguments) == 4 && isFaceColorSpec(inputArguments{4})
      explicitFaceColor = parseFaceColor(inputArguments{4});
      inputArguments = inputArguments(1:3);
    end
  end
  if ~isempty(explicitFaceColor)
    propertiesList = [{'FaceColor', explicitFaceColor}, propertiesList];
  end

  nbInputArguments = length(inputArguments);
  XData = [];
  YData = [];
  ZData = [];
  CData = [];
  haveCData = false;
  FaceVertexCData = [];
  % Default face/edge is the dark-gray axes foreground (33/255), matching the
  % factory patch defaults -- not pure black.
  FaceColorDefault = [0.129411764705882, 0.129411764705882, 0.129411764705882];
  EdgeColorDefault = [0.129411764705882, 0.129411764705882, 0.129411764705882];

  if (nbInputArguments == 2 && ~isempty(explicitFaceColor))
    XData = inputArguments{1};
    YData = inputArguments{2};
  elseif (nbInputArguments == 3 && isempty(explicitFaceColor))
    % h = patch(X, Y, C)
    XData = inputArguments{1};
    YData = inputArguments{2};
    CData = inputArguments{3};
    haveCData = true;
  elseif (nbInputArguments == 3 && ~isempty(explicitFaceColor))
    XData = inputArguments{1};
    YData = inputArguments{2};
    ZData = inputArguments{3};
  elseif (nbInputArguments == 4)
    % h = patch(X, Y, Z, C)
    XData = inputArguments{1};
    YData = inputArguments{2};
    ZData = inputArguments{3};
    CData = inputArguments{4};
    haveCData = true;
  elseif (nbInputArguments > 4)
    error('Nelson:tooManyInputs', 'Too many input arguments.');
  elseif (nbInputArguments > 0)
    error('Nelson:notEnoughInputs', 'Not enough input arguments.');
  end


  if (isvector(XData))
    XData = XData(:);
    YData = YData(:);
    ZData = ZData(:);
    if (haveCData && isnumeric(CData))
      if (isvector(CData) && numel(CData) == numel(XData))
        CData = CData(:);
      elseif (size(CData, 1) ~= numel(XData) && size(CData, 2) == numel(XData))
        CData = CData.';
      end
    end
  end

  args = struct(propertiesList{:});
  ParentAsProperty = getValueFromStruct(args, 'Parent');
  if isfield(args, 'Parent')
    rmfield(args, 'Parent');
  end

  XDataAsProperty = getValueFromStruct(args, 'XData');
  if isfield(args, 'XData')
    rmfield(args, 'XData');
  end

  YDataAsProperty = getValueFromStruct(args, 'YData');
  if isfield(args, 'YData')
    rmfield(args, 'YData');
  end

  ZDataAsProperty = getValueFromStruct(args, 'ZData');
  if isfield(args, 'ZData')
    rmfield(args, 'ZData');
  end

  CDataAsProperty = getValueFromStruct(args, 'CData');
  if isfield(args, 'CData')
    rmfield(args, 'CData');
  end

  FacesAsProperty = getValueFromStruct(args, 'Faces');
  if isfield(args, 'Faces')
    rmfield(args, 'Faces');
  end

  FaceAlphasAsProperty = getValueFromStruct(args, 'FaceAlpha');
  if isfield(args, 'FaceAlpha')
    rmfield(args, 'FaceAlpha');
  end

  VerticesAsProperty = getValueFromStruct(args, 'Vertices');
  if isfield(args, 'Vertices')
    rmfield(args, 'Vertices');
  end

  FaceVertexCDataAsProperty = getValueFromStruct(args, 'FaceVertexCData');
  if isfield(args, 'FaceVertexCData')
    rmfield(args, 'FaceVertexCData');
  end

  FaceColorAsProperty = getValueFromStruct(args, 'FaceColor');
  if isfield(args, 'FaceColor')
    rmfield(args, 'FaceColor');
  end

  EdgeColorAsProperty = getValueFromStruct(args, 'EdgeColor');
  if isfield(args, 'EdgeColor')
    rmfield(args, 'EdgeColor');
  end

  CDataMappingAsProperty = getValueFromStruct(args, 'CDataMapping');
  if isfield(args, 'CDataMapping')
    rmfield(args, 'CDataMapping');
  end

  if isempty(CDataMappingAsProperty)
    CDataMapping = 'scaled';
  else
    CDataMapping = CDataMappingAsProperty;
  end

  if isempty(ParentAsProperty)
    if isempty(ax)
      Parent = gca();
    else
      Parent = ax;
    end
  else
    Parent = ParentAsProperty;
  end
  colorAxes = Parent;
  if isgraphics(Parent, 'hggroup') || isgraphics(Parent, 'hgtransform')
    colorAxes = ancestor(Parent, 'axes');
  end

  if ~isempty(CDataMappingAsProperty) && ~any(strcmp(CDataMapping, {'scaled', 'direct'}))
    error('Nelson:patch:invalidCDataMapping', 'CDataMapping scaled or direct value expected.');
  end

  if ~isempty(XDataAsProperty)
    XData = XDataAsProperty;
  end

  if ~isempty(YDataAsProperty)
    YData = YDataAsProperty;
  end

  if ~isempty(ZDataAsProperty)
    ZData = ZDataAsProperty;
  end

  if ~isempty(CDataAsProperty)
    CData = CDataAsProperty;
  end

  if isempty(VerticesAsProperty)
    if ~isequal(size(XData), size(YData)) || length(size(XData)) > 2 ...
        || (~isempty(ZData) && ~isequal(size(XData), size(ZData)))
      error('Nelson:dimagree:sizeDataMismatch', 'Size of data mismatch.');
    end
    % 2-D data keeps two vertex columns; Z data adds the third one.
    if isempty(ZData)
      Vertices = [XData(:), YData(:)];
    else
      Vertices = [XData(:), YData(:), ZData(:)];
    end
  else
    Vertices = VerticesAsProperty;
  end

  if ~isempty(FacesAsProperty)
    Faces = FacesAsProperty;
  else
    [nx, ny] = size(XData);
    if (nx == 1)
      Faces = reshape(1:nx * ny, [ny, nx])';
    else
      Faces = reshape(1:nx * ny, size(XData))';
    end
  end

  haveColorData = haveCData || ~isempty(CDataAsProperty);
  perVertexColor = false;
  if ~isempty(CDataAsProperty)
    CData = CDataAsProperty;
  end

  % Without color data the color properties keep their defaults (and their auto modes).
  if ~isempty(FaceVertexCDataAsProperty)
    FaceVertexCData = FaceVertexCDataAsProperty;
  elseif haveColorData
    if isnumeric(CData)
      [FaceVertexCData, perVertexColor] = patchColorData(XData, CData);
      CData = patchStoredCData(CData);
    elseif ischar(CData)
      if strcmp(CData, 'none')
        FaceVertexCData = CData;
      else
        FaceVertexCData = validatecolor(CData);
      end
    else
      error('Nelson:patch:stringColorOrExpected', 'String color or numeric value expected.'),
    end
  end

  if ~isempty(FaceColorAsProperty)
    FaceColor = FaceColorAsProperty;
  else
    if ~haveCData
      FaceColor = FaceColorDefault;
    elseif perVertexColor
      FaceColor = 'interp';
    else
      FaceColor = 'flat';
    end
  end

  if ~isempty(EdgeColorAsProperty)
    EdgeColor = EdgeColorAsProperty;
  else
    EdgeColor = EdgeColorDefault;
  end

  if ~isempty(FaceAlphasAsProperty)
    FaceAlpha = FaceAlphasAsProperty;
  else
    FaceAlpha = 1;
  end

  args.Parent = Parent;
  args.XData = XData;
  args.YData = YData;
  args.ZData = ZData;
  if haveColorData
    args.CData = CData;
  end
  args.Faces = Faces;
  args.Vertices = Vertices;
  if ~isempty(FaceVertexCData)
    args.FaceVertexCData = FaceVertexCData;
  end
  args.FaceColor = FaceColor;
  args.EdgeColor = EdgeColor;
  args.FaceAlpha = FaceAlpha;

  args = reshape([fieldnames(args)'; struct2cell(args)'], 1, []);

end
%=============================================================================
function color = parseFaceColor(value)
  if isnumeric(value)
    color = value(:).';
  elseif strcmp(value, 'none')
    color = value;
  else
    color = validatecolor(value);
  end
end
%=============================================================================
function tf = isPatchPropertyName(value)
  tf = graphicsIsPropertyNameToken(value, 'patch');
end
%=============================================================================
function tf = isFaceColorSpec(value)
  tf = (ischar(value) && ~isPatchPropertyName(value)) ...
    || (isnumeric(value) && isequal(size(value), [1 3]));
end
%=============================================================================
function tf = hasPatchProperty(propertiesList, name)
  tf = false;
  for k = 1:2:length(propertiesList)
    if ischar(propertiesList{k}) && strcmpi(propertiesList{k}, name)
      tf = true;
      return
    end
  end
end
%=============================================================================
function value = getValueFromStruct(st, name)
  value = [];
  if isfield(st, name)
    value = st.(name);
  end
end
%=============================================================================
function [faceVertexCData, perVertex] = patchColorData(XData, CData)
  % Faces are the columns of the vertex data: m vertices per face, n faces.
  % One value (or RGB triplet) per face colors flat; one per vertex interpolates.
  perVertex = false;
  faceVertexCData = CData;
  if isempty(CData) || isscalar(CData)
    return
  end
  [m, n] = size(XData);
  vertexCount = m * n;
  if ndims(CData) == 3 && size(CData, 3) == 3
    colorCount = size(CData, 1) * size(CData, 2);
    if colorCount == vertexCount || colorCount == n
      perVertex = colorCount == vertexCount && colorCount ~= n;
      faceVertexCData = reshape(CData, colorCount, 3);
    end
    return
  end
  if ~ismatrix(CData)
    return
  end
  count = numel(CData);
  if count == vertexCount && count ~= n
    perVertex = true;
    faceVertexCData = CData(:);
  elseif count == n && isvector(CData)
    faceVertexCData = CData(:);
  end
end
%=============================================================================
function CData = patchStoredCData(CData)
  if isvector(CData) && ~isscalar(CData)
    CData = CData(:);
  elseif ndims(CData) == 3 && size(CData, 1) == 1
    CData = reshape(CData, size(CData, 2), 1, size(CData, 3));
  end
end
%=============================================================================
