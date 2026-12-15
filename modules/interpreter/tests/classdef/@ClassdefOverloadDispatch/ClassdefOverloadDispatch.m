%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef ClassdefOverloadDispatch
  properties
    Value
  end

  methods
    function obj = ClassdefOverloadDispatch(value)
      if nargin == 0
        value = [];
      end
      obj.Value = value;
    end

    function tf = isnan(obj)
      tf = isnan(obj.Value);
    end

    function resolution = resolvePrivateDispatch(obj)
      resolution = nelson.introspection.resolvefunction('privateDispatch', 'ArgumentTypes', ...
        {'ClassdefOverloadDispatch'});
    end
  end

  methods (Access = private)
    function result = privateDispatch(obj)
      global resolvefunction_private_dispatch_marker
      resolvefunction_private_dispatch_marker = 1;
      result = obj.Value;
    end
  end
end
