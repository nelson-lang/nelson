%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef ClassdefMIDefaultBothCalls < ClassdefMIDefaultBaseA & ClassdefMIDefaultBaseB
  methods
    function this = ClassdefMIDefaultBothCalls(v)
      this@ClassdefMIDefaultBaseA(v);
      this@ClassdefMIDefaultBaseB();
    end
  end
end
