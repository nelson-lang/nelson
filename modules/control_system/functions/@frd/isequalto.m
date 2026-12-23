%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = isequalto(varargin)
  % true when all the models have the same properties
  narginchk(2, Inf);
  nargoutchk(0, 1);
  first = lti.modelList(varargin{1});
  res = true;
  for k = 2:nargin
    other = lti.modelList(varargin{k});
    res = isa(varargin{1}, 'frd') && isa(varargin{k}, 'frd') && isequal(size(first), size(other));
    for j = 1:numel(first)
      res = res && isequalto(struct(first{j}), struct(other{j}));
    end
    if ~res
      return
    end
  end
end
%=============================================================================
