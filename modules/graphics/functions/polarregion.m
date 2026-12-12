%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = polarregion(varargin)
  % polarregion(thetaSpans, radiusSpans), polarregion(pax, ...), polarregion(..., Name, Value):
  % sectors of a polar axes bounded in angle (radians) and in radius
  nargoutchk(0, 1);
  narginchk(2, inf);
  handle = polarRegionImpl('polar', varargin);
  if nargout > 0
    varargout{1} = handle;
  end
end
%=============================================================================
