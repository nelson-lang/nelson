%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef ClassdefMIDefaultBaseA < handle
  properties
    x = 0
  end
  methods
    function this = ClassdefMIDefaultBaseA(v)
      if nargin > 0
        this.x = v;
      end
    end
  end
end
