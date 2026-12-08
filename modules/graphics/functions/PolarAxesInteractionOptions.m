%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Interaction options of a polar axes (pax.InteractionOptions): a value that is
% read, changed and assigned back to the axes.
%=============================================================================
classdef PolarAxesInteractionOptions
  properties
    DatatipsSupported = nelson.lang.OnOffSwitchState.on
    DatatipsPlacementMethod = "vertex"
  end
  methods
    function disp(obj)
      interactionOptionsDisplay(obj);
    end
    function display(obj, varargin)
      name = '';
      if nargin > 1 && ischar(varargin{1})
        name = varargin{1};
      end
      interactionOptionsDisplay(obj, name);
    end
    function obj = set.DatatipsSupported(obj, value)
      obj.DatatipsSupported = interactionOptionsOnOff(value, 'DatatipsSupported');
    end
    function obj = set.DatatipsPlacementMethod(obj, value)
      obj.DatatipsPlacementMethod = interactionOptionsMember(value, ...
        {'vertex', 'interpolate'}, 'DatatipsPlacementMethod');
    end
  end
end
%=============================================================================
