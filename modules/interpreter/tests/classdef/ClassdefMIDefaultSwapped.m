%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef ClassdefMIDefaultSwapped < ClassdefMIDefaultBaseB & ClassdefMIDefaultBaseA
  methods
    function this = ClassdefMIDefaultSwapped(v)
      this@ClassdefMIDefaultBaseA(v);
    end
  end
end
