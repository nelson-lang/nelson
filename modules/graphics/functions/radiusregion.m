%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = radiusregion(varargin)
  % radiusregion(r1, r2), radiusregion(spans), radiusregion(pax, ...), radiusregion(..., Name, Value):
  % rings of a polar axes between two radii
  nargoutchk(0, 1);
  narginchk(1, inf);
  handle = polarRegionImpl('radius', varargin);
  if nargout > 0
    varargout{1} = handle;
  end
end
%=============================================================================
