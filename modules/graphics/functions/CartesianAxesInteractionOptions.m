%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Interaction options of a Cartesian axes (ax.InteractionOptions): a value that is
% read, changed and assigned back to the axes.
%=============================================================================
classdef CartesianAxesInteractionOptions
  properties
    LimitsDimensions = "xyz"
    OuterXLimits = [0 0]
    OuterYLimits = [0 0]
    OuterZLimits = [0 0]
    PanSupported = nelson.lang.OnOffSwitchState.on
    ZoomSupported = nelson.lang.OnOffSwitchState.on
    RotateSupported = nelson.lang.OnOffSwitchState.on
    BrushSupported = nelson.lang.OnOffSwitchState.on
    RestoredXLimits = [0 0]
    RestoredYLimits = [0 0]
    RestoredZLimits = [0 0]
    RestoredView = [0 0]
    PanLimitsBounded = nelson.lang.OnOffSwitchState.off
    ZoomLimitsBounded = nelson.lang.OnOffSwitchState.on
    RotateIndicator = "none"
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
    function obj = set.LimitsDimensions(obj, value)
      obj.LimitsDimensions = interactionOptionsMember(value, ...
        {'x', 'y', 'z', 'xy', 'xz', 'yz', 'xyz'}, 'LimitsDimensions');
    end
    function obj = set.OuterXLimits(obj, value)
      obj.OuterXLimits = interactionOptionsLimits(value, 'OuterXLimits');
    end
    function obj = set.OuterYLimits(obj, value)
      obj.OuterYLimits = interactionOptionsLimits(value, 'OuterYLimits');
    end
    function obj = set.OuterZLimits(obj, value)
      obj.OuterZLimits = interactionOptionsLimits(value, 'OuterZLimits');
    end
    function obj = set.PanSupported(obj, value)
      obj.PanSupported = interactionOptionsOnOff(value, 'PanSupported');
    end
    function obj = set.ZoomSupported(obj, value)
      obj.ZoomSupported = interactionOptionsOnOff(value, 'ZoomSupported');
    end
    function obj = set.RotateSupported(obj, value)
      obj.RotateSupported = interactionOptionsOnOff(value, 'RotateSupported');
    end
    function obj = set.BrushSupported(obj, value)
      obj.BrushSupported = interactionOptionsOnOff(value, 'BrushSupported');
    end
    function obj = set.RestoredXLimits(obj, value)
      obj.RestoredXLimits = interactionOptionsLimits(value, 'RestoredXLimits');
    end
    function obj = set.RestoredYLimits(obj, value)
      obj.RestoredYLimits = interactionOptionsLimits(value, 'RestoredYLimits');
    end
    function obj = set.RestoredZLimits(obj, value)
      obj.RestoredZLimits = interactionOptionsLimits(value, 'RestoredZLimits');
    end
    function obj = set.RestoredView(obj, value)
      obj.RestoredView = interactionOptionsLimits(value, 'RestoredView', false);
    end
    function obj = set.PanLimitsBounded(obj, value)
      obj.PanLimitsBounded = interactionOptionsOnOff(value, 'PanLimitsBounded');
    end
    function obj = set.ZoomLimitsBounded(obj, value)
      obj.ZoomLimitsBounded = interactionOptionsOnOff(value, 'ZoomLimitsBounded');
    end
    function obj = set.RotateIndicator(obj, value)
      obj.RotateIndicator = interactionOptionsMember(value, ...
        {'none', 'azimuthelevation'}, 'RotateIndicator');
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
