%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function exportgraphics(varargin)
  narginchk(2, Inf);
  nargoutchk(0, 0);
  args = convertStringToCharArgs(varargin);
  [fig, area] = exportgraphicsArea(args{1});
  [filename, format] = exportgraphicsFile(args{2});
  options = exportgraphicsOptions(args(3:end), format);
  scale = options.Resolution / 96;
  exportArgs = {'Tight', options.Tight, 'Padding', options.Padding, ...
    'Picture', options.Picture};
  % 'figure' padding keeps the whole figure, whatever the object
  if ~isempty(area) && options.Tight
    exportArgs = [exportArgs, {'Region', area}];
  end
  if ~isempty(options.Background)
    exportArgs = [exportArgs, {'Background', options.Background}];
  end
  if strcmp(format, 'eps')
    % an EPS file draws its colors as gray levels itself
    if strcmp(options.Colorspace, 'gray')
      exportArgs = [exportArgs, {'ColorMode', 'gray'}];
    end
  elseif strcmp(format, 'gif') || (strcmp(options.Colorspace, 'gray') && ~strcmp(format, 'emf'))
    % drawn as a png first, then turned gray or added to the animation
    temporary = [tempname(), '.png'];
    cleanup = onCleanup(@() exportgraphicsDelete(temporary));
    nelson.graphics.internal.webExportGraphics(fig, temporary, scale, 'png', exportArgs{:});
    picture = imread(temporary);
    if strcmp(options.Colorspace, 'gray')
      picture = exportgraphicsGray(picture);
    end
    if strcmp(format, 'gif')
      writeMode = 'overwrite';
      if options.Append && isfile(filename)
        writeMode = 'append';
      end
      imwrite(picture, filename, 'gif', 'WriteMode', writeMode, 'DelayTime', 0.08);
    else
      imwrite(picture, filename, format);
    end
    return
  end
  if options.Append && isfile(filename)
    error('Nelson:exportgraphics:appendUnsupported', ...
      'Pages cannot be added to an existing PDF file.');
  end
  nelson.graphics.internal.webExportGraphics(fig, filename, scale, format, exportArgs{:});
end
%=============================================================================
function [fig, area] = exportgraphicsArea(obj)
  % area: [x y width height] of the object in pixels from the top-left corner of its figure
  fig = [];
  area = [];
  if ~(isscalar(obj) && isgraphics(obj))
    error('Nelson:exportgraphics:invalidHandle', 'Object is not valid for export.');
  end
  if isgraphics(obj, 'figure')
    fig = obj;
    return
  end
  fig = ancestor(obj, 'figure');
  if isempty(fig) || ~exportgraphicsIsExportable(obj)
    error('Nelson:exportgraphics:invalidHandle', 'Object is not valid for export.');
  end
  box = exportgraphicsPixelBox(obj);
  figureBox = getpixelposition(fig);
  area = [box(1), figureBox(4) - box(2) - box(4), box(3), box(4)];
end
%=============================================================================
function tf = exportgraphicsIsExportable(obj)
  tf = isprop(obj, 'OuterPosition') || isgraphics(obj, 'uipanel') ...
    || isgraphics(obj, 'uitab') || isgraphics(obj, 'uibuttongroup') ...
    || isgraphics(obj, 'uicontainer') || isgraphics(obj, 'uigridlayout');
end
%=============================================================================
function box = exportgraphicsPixelBox(obj)
  % an object with an outer box keeps its labels and title: that box is searched
  if ~isprop(obj, 'OuterPosition')
    box = getpixelposition(obj, true);
    return
  end
  parent = get(obj, 'Parent');
  if isgraphics(parent, 'figure')
    origin = [0 0];
    parentBox = getpixelposition(parent);
  else
    parentBox = getpixelposition(parent, true);
    origin = parentBox(1:2);
  end
  units = get(obj, 'Units');
  outer = get(obj, 'OuterPosition');
  switch units
    case 'normalized'
      outer = outer .* [parentBox(3), parentBox(4), parentBox(3), parentBox(4)];
    case 'pixels'
    otherwise
      set(obj, 'Units', 'pixels');
      outer = get(obj, 'OuterPosition');
      set(obj, 'Units', units);
  end
  box = [origin + outer(1:2), outer(3:4)];
end
%=============================================================================
function [filename, format] = exportgraphicsFile(filename)
  if ~(ischar(filename) && (isrow(filename) || isempty(filename)))
    error('Nelson:exportgraphics:invalidFilename', ...
      'File name must be a character vector or a string scalar.');
  end
  [~, name, extension] = fileparts(filename);
  if isempty(name) || isempty(extension)
    error('Nelson:exportgraphics:missingExtension', ...
      'The file name must have a name and an extension.');
  end
  format = lower(extension(2:end));
  switch format
    case {'png', 'jpg', 'gif', 'pdf', 'svg', 'eps'}
    case 'emf'
      if ~ispc()
        error('Nelson:exportgraphics:emfWindowsOnly', 'EMF files are supported only on Windows.');
      end
    case 'jpeg'
      format = 'jpg';
    case {'tif', 'tiff'}
      format = 'tif';
    otherwise
      error('Nelson:exportgraphics:invalidFormat', ...
        'File format ''%s'' is not supported for export.', format);
  end
end
%=============================================================================
function options = exportgraphicsOptions(args, format)
  if mod(numel(args), 2) ~= 0
    error('Nelson:exportgraphics:invalidNameValue', 'Name-value arguments must come in pairs.');
  end
  options = struct('Resolution', 150, 'Tight', true, 'Padding', 2, 'Picture', false, ...
    'Background', [], 'Colorspace', 'rgb', 'Append', false);
  for k = 1:2:numel(args)
    name = args{k};
    value = args{k + 1};
    if ~ischar(name)
      error('Nelson:exportgraphics:invalidNameValue', 'Option name must be text.');
    end
    switch lower(name)
      case 'resolution'
        if ~(isnumeric(value) && isscalar(value) && isreal(value) && isfinite(value) && value > 0)
          error('Nelson:exportgraphics:invalidResolution', 'Resolution must be a positive number.');
        end
        options.Resolution = double(value);
      case 'contenttype'
        options.Picture = exportgraphicsContentType(value, format);
      case 'backgroundcolor'
        options.Background = exportgraphicsBackground(value);
      case 'colorspace'
        if ~(ischar(value) && any(strcmpi(value, {'rgb', 'gray', 'cmyk'})))
          error('Nelson:exportgraphics:invalidColorspace', ...
            'Colorspace must be ''rgb'', ''gray'' or ''cmyk''.');
        end
        options.Colorspace = lower(value);
      case 'append'
        if ~((islogical(value) || isnumeric(value)) && isscalar(value))
          error('Nelson:exportgraphics:invalidAppend', 'Append must be true or false.');
        end
        options.Append = logical(value);
        if options.Append && ~any(strcmp(format, {'pdf', 'gif'}))
          error('Nelson:exportgraphics:invalidAppend', ...
            'Append is supported only for PDF and GIF files.');
        end
      case 'padding'
        [options.Tight, options.Padding] = exportgraphicsPadding(value);
      otherwise
        error('Nelson:exportgraphics:invalidNameValue', 'Unknown option: ''%s''.', name);
    end
  end
end
%=============================================================================
function picture = exportgraphicsContentType(value, format)
  if ~(ischar(value) && any(strcmpi(value, {'auto', 'image', 'vector'})))
    error('Nelson:exportgraphics:invalidContentType', ...
      'ContentType must be ''auto'', ''image'' or ''vector''.');
  end
  % a raster file is a picture whatever is asked
  picture = strcmpi(value, 'image') && any(strcmp(format, {'pdf', 'svg', 'eps', 'emf'}));
end
%=============================================================================
function background = exportgraphicsBackground(value)
  background = [];
  if ischar(value) && any(strcmpi(value, {'current', 'none'}))
    return
  end
  background = double(validatecolor(value));
end
%=============================================================================
function [tight, padding] = exportgraphicsPadding(value)
  % 'tight' keeps two pixels around what is drawn, 'figure' the whole figure
  if ischar(value) && strcmpi(value, 'tight')
    tight = true;
    padding = 2;
  elseif ischar(value) && strcmpi(value, 'figure')
    tight = false;
    padding = 0;
  elseif isnumeric(value) && isscalar(value) && isreal(value) && value >= 0 ...
      && isfinite(value) && value == round(value)
    tight = true;
    padding = double(value);
  else
    error('Nelson:exportgraphics:invalidPadding', ...
      'Padding must be ''figure'', ''tight'' or a nonnegative integer.');
  end
end
%=============================================================================
function picture = exportgraphicsGray(picture)
  if size(picture, 3) == 3
    level = 0.2989 * double(picture(:, :, 1)) + 0.5870 * double(picture(:, :, 2)) ...
      + 0.1140 * double(picture(:, :, 3));
    picture = repmat(cast(round(level), class(picture)), [1, 1, 3]);
  end
end
%=============================================================================
function exportgraphicsDelete(filename)
  if isfile(filename)
    delete(filename);
  end
end
%=============================================================================
