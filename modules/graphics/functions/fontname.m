%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function fontname(varargin)
  narginchk(1, 2);
  args = convertStringToCharArgs(varargin);
  [targets, name] = fontNameArguments(args);
  objects = fontObjects(targets, 'FontName');
  for k = 1:numel(objects)
    if strcmpi(name, 'default')
      set(objects(k), 'FontName', defaultFontName(objects(k)));
    else
      set(objects(k), 'FontName', name);
    end
  end
end
%=============================================================================
function [targets, name] = fontNameArguments(args)
  targets = gcf();
  name = args{end};
  if numel(args) == 2
    targets = args{1};
    if isempty(targets) || ~all(isgraphics(targets(:)))
      error('Nelson:fontname:invalidObject', 'First argument must be graphics objects.');
    end
  end
  if ~(ischar(name) && (isrow(name) || isempty(name)))
    error('Nelson:fontname:invalidName', 'Value must be a character vector or string scalar.');
  end
end
%=============================================================================
function name = defaultFontName(h)
  % ui controls have their own default font
  if isgraphics(h, 'uicontrol')
    name = get(groot, 'DefaultUicontrolFontName');
  else
    name = get(groot, 'DefaultAxesFontName');
  end
end
%=============================================================================
