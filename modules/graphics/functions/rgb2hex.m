%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function hexColors = rgb2hex(rgb, varargin)
  narginchk(1, 3);
  nargoutchk(0, 1);
  shorthand = rgb2hexShorthand(varargin);
  if ~(isa(rgb, 'double') || isa(rgb, 'single') || isa(rgb, 'uint8') || isa(rgb, 'uint16'))
    error('Nelson:rgb2hex:invalidType', 'RGB values must be double, single, uint8 or uint16.');
  end
  if isempty(rgb)
    hexColors = strings(0, 0);
    return
  end
  [rows, shape] = rgb2hexLevels(rgb);
  if shorthand
    codes = arrayfun(@(k) ['#', reshape(dec2hex(round(rows(k, :) * 15), 1)', 1, [])], ...
      (1:size(rows, 1))', 'UniformOutput', false);
  else
    codes = arrayfun(@(k) ['#', reshape(dec2hex(round(rows(k, :) * 255), 2)', 1, [])], ...
      (1:size(rows, 1))', 'UniformOutput', false);
  end
  hexColors = reshape(string(codes), shape);
end
%=============================================================================
function [rows, shape] = rgb2hexLevels(rgb)
  % one color per row, with levels between 0 and 1 whatever the class
  if ismatrix(rgb) && size(rgb, 2) == 3
    shape = [size(rgb, 1), 1];
  elseif ndims(rgb) == 3 && size(rgb, 3) == 3
    shape = [size(rgb, 1), size(rgb, 2)];
  else
    error('Nelson:rgb2hex:invalidShape', 'RGB values must be an m-by-3 or m-by-n-by-3 array.');
  end
  rows = reshape(double(rgb), [], 3);
  if isa(rgb, 'uint8')
    rows = rows / 255;
  elseif isa(rgb, 'uint16')
    rows = rows / 65535;
  elseif any(rows(:) < 0 | rows(:) > 1 | isnan(rows(:)))
    error('Nelson:rgb2hex:outOfRange', 'Double or single RGB values must be in the range [0, 1].');
  end
end
%=============================================================================
function shorthand = rgb2hexShorthand(args)
  shorthand = false;
  if isempty(args)
    return
  end
  args = convertStringToCharArgs(args);
  if numel(args) ~= 2 || ~ischar(args{1}) || ~strcmpi(args{1}, 'Shorthand')
    error('Nelson:rgb2hex:invalidOption', 'Expected the ''Shorthand'' option.');
  end
  value = args{2};
  if ~((islogical(value) || isnumeric(value)) && isscalar(value))
    error('Nelson:rgb2hex:invalidShorthand', 'Shorthand must be true or false.');
  end
  shorthand = logical(value);
end
%=============================================================================
