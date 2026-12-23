%=============================================================================
% Copyright (c) 2017 October Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = gram(varargin)
  if lti.isModelArray(varargin{:})
    varargout = lti.mapOutputs(nargout, @gram, varargin);
    return
  end
  error('Nelson:control_system:notSupported', 'Command cannot be used for models of class ''tf''.');
end
%=============================================================================
