%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = openfig(varargin)
  narginchk(0, 3);
  nargoutchk(0, 1);

  filename = 'Untitled.fig';
  reuse = false;
  visibleAction = '';
  firstOption = 1;
  if nargin >= 1
    filename = localScalarText(varargin{1});
    firstOption = 2;
  end

  for k = firstOption:nargin
    [reuse, visibleAction] = localCheckOption(varargin{k}, reuse, visibleAction);
  end

  filename = localFigFilename(filename);
  if localIsMatFigFile(filename)
    fig = localOpenMatFigFile(filename, visibleAction, reuse);
  else
    loaded = loadnh5(filename, 'nelson_fig_payload');
    if ~isfield(loaded, 'nelson_fig_payload')
      error('Nelson:openfig:invalidFile', 'Invalid Nelson figure file.');
    end
    fig = nelson.graphics.internal.openFigure(loaded.nelson_fig_payload, filename, visibleAction, reuse);
  end
  if nargout == 1
    varargout{1} = fig;
  else
    varargout = {};
  end
end
%=============================================================================
function tf = localIsMatFigFile(filename)
  % A MAT-file (level 5) has a 128-byte header ending with its version and 'IM'.
  tf = false;
  fid = fopen(filename, 'r');
  if fid < 0
    return
  end
  header = fread(fid, 128, 'uint8=>uint8')';
  fclose(fid);
  tf = numel(header) == 128 && isequal(header(125:128), uint8([0 1 'IM']));
end
function fig = localOpenMatFigFile(filename, visibleAction, reuse)
  if reuse
    opened = findobj(groot, 'Type', 'figure', 'FileName', filename);
    if ~isempty(opened)
      fig = opened(1);
      figure(fig);
      return
    end
  end
  fig = nelson.graphics.internal.openFigFile(filename, visibleAction);
end
function txt = localScalarText(value)
  if isStringScalar(value)
    txt = char(value);
  elseif ischar(value)
    txt = value;
  else
    error('Nelson:validators:mustBeTextScalar', '%s must be a character vector or string scalar.', 'Filename');
  end
  if isempty(txt)
    error('Nelson:graphics:filenameIsEmpty', 'Filename is empty.');
  end
end
%=============================================================================
function filename = localFigFilename(filename)
  [~, ~, ext] = fileparts(filename);
  if isempty(ext)
    filename = [filename, '.fig'];
  elseif ~strcmpi(ext, '.fig')
    error('Nelson:graphics:figFileExpected', 'FIG file expected.');
  end
  filename = fullpath(filename);
end
%=============================================================================
function [reuse, visibleAction] = localCheckOption(value, reuse, visibleAction)
  option = lower(localScalarText(value));
  switch option
    case 'new'
      reuse = false;
    case 'reuse'
      reuse = true;
    case 'visible'
      visibleAction = 'visible';
    case 'invisible'
      visibleAction = 'invisible';
    case 'auto'
      visibleAction = '';
    otherwise
      error('Nelson:openfig:invalidOption', 'Invalid option.');
  end
end
%=============================================================================
