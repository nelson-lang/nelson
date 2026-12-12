%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = thetaregion(varargin)
  % thetaregion(t1, t2), thetaregion(spans), thetaregion(pax, ...), thetaregion(..., Name, Value):
  % angular sectors of a polar axes between two angles (radians)
  nargoutchk(0, 1);
  narginchk(1, inf);
  handle = polarRegionImpl('theta', varargin);
  if nargout > 0
    varargout{1} = handle;
  end
end
%=============================================================================
