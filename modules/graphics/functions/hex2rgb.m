%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function rgb = hex2rgb(hexColors, varargin)
  narginchk(1, 3);
  nargoutchk(0, 1);
  outputType = hex2rgbOutputType(varargin);
  if ischar(hexColors) && ~isempty(hexColors)
    hexColors = cellstr(hexColors);
  end
  if isstring(hexColors)
    hexColors = cellstr(hexColors);
  end
  if ~iscellstr(hexColors) && ~(ischar(hexColors) && isempty(hexColors))
    error('Nelson:hex2rgb:invalidHex', ...
      'Hexadecimal color codes must be ''#'' followed by 3 or 6 hexadecimal digits.');
  end
  if ischar(hexColors)
    hexColors = cell(0, 1);
  end
  shape = size(hexColors);
  levels = zeros(numel(hexColors), 3);
  for k = 1:numel(hexColors)
    levels(k, :) = hex2rgbLevels(hexColors{k});
  end
  % a vector of codes gives one row per color; an array of codes, one page per component
  if numel(shape) == 2 && (shape(1) == 1 || shape(2) == 1 || isempty(hexColors))
    rgb = levels;
  else
    rgb = reshape(levels, [shape, 3]);
  end
  switch outputType
    case 'double'
      rgb = rgb / 255;
    case 'single'
      rgb = single(rgb / 255);
    case 'uint8'
      rgb = uint8(rgb);
    case 'uint16'
      rgb = uint16(rgb * 257);
  end
end
%=============================================================================
function outputType = hex2rgbOutputType(args)
  outputType = 'double';
  if isempty(args)
    return
  end
  args = convertStringToCharArgs(args);
  if numel(args) ~= 2 || ~ischar(args{1}) || ~strcmpi(args{1}, 'OutputType')
    error('Nelson:hex2rgb:invalidOption', 'Expected the ''OutputType'' option.');
  end
  outputType = args{2};
  if ~(ischar(outputType) && any(strcmp(outputType, {'double', 'single', 'uint8', 'uint16'})))
    error('Nelson:hex2rgb:invalidOutputType', ...
      'OutputType must be ''double'', ''single'', ''uint8'' or ''uint16''.');
  end
end
%=============================================================================
function levels = hex2rgbLevels(code)
  % levels from 0 to 255 of one '#RGB' or '#RRGGBB' code
  digits = '';
  if numel(code) > 1 && code(1) == '#'
    digits = code(2:end);
  end
  if ~any(numel(digits) == [3, 6]) || ~all(isstrprop(digits, 'xdigit'))
    error('Nelson:hex2rgb:invalidHex', ...
      'Hexadecimal color codes must be ''#'' followed by 3 or 6 hexadecimal digits.');
  end
  if numel(digits) == 3
    digits = digits([1 1 2 2 3 3]);
  end
  levels = hex2dec(reshape(digits, 2, 3)')';
end
%=============================================================================
