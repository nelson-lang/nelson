%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = size(varargin)
  narginchk(1, 2);
  if lti.isModelArray(varargin{1})
    varargout = lti.arraySize(varargin{1}, nargout, varargin{2:end});
    return
  end
  nargoutchk(0, 3);

  sys = varargin{1};
  if isempty(sys.A) && isempty(sys.B) && isempty(sys.C) && ~isempty(sys.D)
    p = size(sys.D, 1);
    m = size(sys.D, 2);
    n = size(sys.A, 1);
  else
    p = size(sys.C, 1);
    m = size(sys.B, 2);
    n = size(sys.A, 1);
  end

  if (nargout == 0 && nargin == 1)
    disp(sprintf(_('State-space model with %d outputs, %d inputs, and %d states.'), p, m, n));
  else
    if (nargin == 2)
      pos = varargin{2};
      if (pos < 1)
        error('Nelson:validators:mustBePositiveInteger', '%s must be a positive integer.', 'Second argument');
      end
      switch pos
        case 1
          varargout{1} = p;
        case 2
          varargout{1} = m;
        case 3
          varargout{1} = 1;
        otherwise
          varargout{1} = 1;
      end
    elseif (nargout < 2)
      varargout{1} = [p, m];
    else
      counts = {p, m, 1};
      varargout = counts(1:nargout);
    end
  end
end
%=============================================================================
