%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function handles = guihandles(varargin)
  narginchk(0, 1);
  if nargin == 0
    h = gcf();
  else
    h = varargin{1};
  end
  fig = [];
  if ~ischar(h) && ~isstring(h) && isscalar(h) && isgraphics(h)
    fig = ancestor(h, 'figure');
  end
  if isempty(fig)
    error('Nelson:guihandles:invalidInput', 'Object must be a figure or one of its descendants.');
  end
  % every object, hidden ones too, whose tag is a valid field name
  handles = struct();
  objects = findall(fig);
  for k = 1:numel(objects)
    tag = get(objects(k), 'Tag');
    if isempty(tag) || ~ischar(tag) || ~isvarname(tag)
      continue
    end
    if isfield(handles, tag)
      handles.(tag) = [handles.(tag), objects(k)];
    else
      handles.(tag) = objects(k);
    end
  end
end
%=============================================================================
