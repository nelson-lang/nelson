%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function print(varargin)
  nargoutchk(0, 0);

  fig = [];
  filename = '';
  device = '';
  resolution = '';

  for k = 1:nargin
    arg = varargin{k};
    if isStringScalar(arg) || (ischar(arg) && isrow(arg)) || isempty(arg)
      txt = localScalarText(arg);
      if startsWith(txt, '-d')
        device = lower(txt);
      elseif startsWith(txt, '-r')
        resolution = lower(txt);
      elseif startsWith(txt, '-')
        % other switches (e.g. '-loose', '-noui') are accepted and ignored.
      else
        filename = txt;
      end
    elseif isgraphics(arg, 'figure')
      fig = arg;
    elseif isnumeric(arg) && isscalar(arg) && isgraphics(arg, 'figure')
      fig = arg;
    else
      error('Nelson:print:invalidArgument', 'Unsupported argument for print.');
    end
  end

  if isempty(fig)
    fig = gcf();
  end
  if ~isgraphics(fig, 'figure')
    error('Nelson:print:expectedFigure', 'Expected figure graphics object.');
  end
  if isempty(filename)
    error('Nelson:print:filenameExpected', 'A filename is required to print to a file.');
  end

  % '-r<dpi>': dots per inch of the output, 96 for one pixel per figure pixel; '-r0' is
  % the screen resolution. Without it the output has 150 dots per inch.
  dpi = [];
  if length(resolution) > 2
    dpi = str2double(resolution(3:end));
    if ~isscalar(dpi) || ~isfinite(dpi) || dpi < 0
      error('Nelson:print:invalidResolution', 'Invalid resolution: %s', resolution);
    end
    if dpi == 0
      scale = localScreenScale(fig);
    else
      scale = dpi / get(groot(), 'ScreenPixelsPerInch');
    end
  end

  format = '';
  if ~isempty(device)
    format = localDeviceToFormat(device);
  end
  if ~isempty(dpi)
    target = localTargetFile(filename, format);
    if ~isempty(target)
      scale = dpi / 96;
      if dpi == 0
        scale = localScreenScale(fig);
      end
      __web_export_graphics__(fig, target, scale);
      return
    end
  end
  if isempty(format)
    saveas(fig, filename);
  else
    saveas(fig, filename, format);
  end
end
%=============================================================================
% Pixels of the screen per figure pixel: what '-r0' draws at.
function scale = localScreenScale(fig)
  scale = get(fig, 'DevicePixelRatio');
  if ~isscalar(scale) || ~isfinite(scale) || scale <= 0
    scale = 1;
  end
end
%=============================================================================
% Full path of the file a print with a resolution writes: the extension of the format is
% added to a name without one. Empty when the name carries another extension than the
% format: saveas then decides.
function target = localTargetFile(filename, format)
  target = '';
  [folder, name, extension] = fileparts(filename);
  if isempty(extension)
    if isempty(format)
      format = 'png';
    end
    extension = ['.', format];
  elseif ~isempty(format) && ~strcmpi(extension(2:end), format) ...
      && ~(strcmpi(format, 'jpg') && strcmpi(extension, '.jpeg')) ...
      && ~(strcmpi(format, 'tif') && strcmpi(extension, '.tiff'))
    return
  end
  if isempty(folder)
    folder = pwd();
  elseif ~localIsAbsolute(folder)
    folder = fullfile(pwd(), folder);
  end
  target = fullfile(folder, [name, extension]);
end
%=============================================================================
function tf = localIsAbsolute(folder)
  tf = folder(1) == '/' || folder(1) == '\' || (length(folder) > 1 && folder(2) == ':');
end
%=============================================================================
function txt = localScalarText(value)
  if isStringScalar(value)
    txt = char(value);
  elseif ischar(value)
    txt = value;
  else
    txt = '';
  end
end
%=============================================================================
function format = localDeviceToFormat(device)
  token = device(3:end);
  switch token
    case 'png'
      format = 'png';
    case {'jpeg', 'jpg'}
      format = 'jpg';
    case 'pdf'
      format = 'pdf';
    case 'svg'
      format = 'svg';
    case {'tiff', 'tiffn', 'tif'}
      format = 'tif';
    case {'bmp', 'bmpmono'}
      format = 'bmp';
    case 'gif'
      format = 'gif';
    case 'webp'
      format = 'webp';
    case 'pcx'
      format = 'pcx';
    case 'tga'
      format = 'tga';
    case {'pbm', 'pgm', 'ppm', 'pnm'}
      format = token;
    otherwise
      error('Nelson:print:unsupportedDevice', 'Unsupported device option: %s', device);
  end
end
%=============================================================================
