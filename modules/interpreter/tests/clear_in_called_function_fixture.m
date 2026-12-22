%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = clear_in_called_function_fixture(mode, varargin)
  [varargout{1:nargout}] = called(mode, varargin{:});
end
%=============================================================================
function r = called(mode, varargin)
  r = numel(varargin);
  switch mode
    case 'local'
      clear varargin;
    case 'base'
      evalin('base', 'clear clearedFromFunction');
  end
end
%=============================================================================
