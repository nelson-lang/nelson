%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = xregion(varargin)
  % xregion(x1, x2), xregion(values), xregion(ax, ...), xregion(..., Name, Value):
  % bands over the whole axes between two x values
  nargoutchk(0, 1);
  narginchk(1, inf);
  handle = constantRegionImpl('x', varargin);
  if nargout > 0
    varargout{1} = handle;
  end
end
%=============================================================================
