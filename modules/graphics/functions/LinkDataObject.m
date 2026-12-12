%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef LinkDataObject < handle
  % The data link state of a figure, as linkdata returns it. Enable ('on' or 'off')
  % is set with linkdata.
  properties (Dependent, SetAccess = private)
    Enable
  end
  properties (Hidden, SetAccess = private)
    Figure
  end
  methods
    function obj = LinkDataObject(fig)
      obj.Figure = fig;
    end
    %=========================================================================
    function value = get.Enable(obj)
      value = 'off';
      if nelson.graphics.internal.linkDataEnabled(obj.Figure)
        value = 'on';
      end
    end
  end
end
%=============================================================================
