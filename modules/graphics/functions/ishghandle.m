%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = ishghandle(h, varargin)
  % tf = ishghandle(h) is true for each element of h that is a valid graphics object.
  % tf = ishghandle(h, type) also requires the object Type to match type.
  narginchk(1, 2);
  tf = isgraphics(h, varargin{:});
end
%=============================================================================
