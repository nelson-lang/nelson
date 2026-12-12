%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = setdiff(varargin)
  % sorted values of the first set missing from the second, on the device; other forms run on the host
  ok = false;
  if nargin == 2 && nargout <= 1
    [ok, a, b] = nelson.gpu.internal.setOperands(varargin{1}, varargin{2}, false);
  end
  if ok
    u = unique(a(:));
    c = u(~ismember(u, b));
    if isrow(a)
      c = c.';
    end
    varargout{1} = c;
    return
  end
  [varargout{1:max(1, nargout)}] = nelson.gpu.internal.host('setdiff', varargin{:});
end
%=============================================================================
