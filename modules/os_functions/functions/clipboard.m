%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = clipboard(action, data)
  % clipboard('copy', data), contents = clipboard('paste'): text of the system clipboard
  narginchk(1, 2);
  if ~(ischar(action) || (isstring(action) && isscalar(action)))
    clipboardUsage();
  end
  switch char(action)
    case 'copy'
      nargoutchk(0, 0);
      if nargin < 2
        error('Nelson:clipboard:notEnoughCopyInputs', 'clipboard requires two input arguments to copy.');
      end
      clipboardCopy(clipboardText(data));
    case 'paste'
      nargoutchk(0, 1);
      varargout{1} = nelson.os.internal.clipboard('paste');
    otherwise
      clipboardUsage();
  end
end
%=============================================================================
function clipboardCopy(text)
  % empty text leaves the clipboard as it was
  if ~isempty(text)
    nelson.os.internal.clipboard('copy', text);
  end
end
%=============================================================================
function text = clipboardText(data)
  % numbers and logical values as mat2str writes them
  if isnumeric(data) || islogical(data)
    text = mat2str(data);
  elseif isstring(data) && isscalar(data)
    text = char(data);
  elseif ischar(data) && (isrow(data) || isempty(data))
    text = data;
  else
    msg = 'Data to copy must be a numeric array, a character vector or a string scalar.';
    error('Nelson:clipboard:invalidData', msg);
  end
end
%=============================================================================
function clipboardUsage()
  error('Nelson:clipboard:invalidAction', 'Usage: clipboard(''copy'', data) or contents = clipboard(''paste'').');
end
%=============================================================================
