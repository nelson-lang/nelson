%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef BrushObject < handle
  % Brush mode object returned by brush(fig): one per figure. Color is the color the
  % figure window brushes data with; the callbacks run around a brushing gesture.
  properties
    Color = [1 0 0]
    ButtonDownFilter = []
    ActionPreCallback = []
    ActionPostCallback = []
    FigureHandle = []
    UseLegacyExplorationModes = nelson.lang.OnOffSwitchState.off
  end
  properties (Dependent)
    % follows the mode of the figure, shared with its toolbar
    Enable
  end
  methods (Static)
    function obj = forFigure(fig)
      % the brush of a figure, created the first time it is asked for
      obj = nelson.graphics.internal.figureModeObject(fig, 'BrushObject', @BrushObject);
    end
  end
  methods
    function obj = BrushObject(fig)
      if nargin > 0
        obj.FigureHandle = fig;
      end
    end
    %=========================================================================
    function obj = set.Color(obj, value)
      obj.Color = BrushObject.colorValue(value);
    end
    %=========================================================================
    function value = get.Enable(obj)
      value = interactionModeEnable(obj.FigureHandle, 'brush');
    end
    %=========================================================================
    function set.Enable(obj, value)
      nelson.graphics.internal.interactionMode(obj.FigureHandle, 'brush', char(interactionOptionsOnOff(value, ...
        'Enable')));
    end
    %=========================================================================
    function obj = set.UseLegacyExplorationModes(obj, value)
      obj.UseLegacyExplorationModes = legacyModesValue(obj.UseLegacyExplorationModes, value);
    end
  end
  methods (Static, Hidden)
    function color = colorValue(value)
      % an RGB triplet, a color name or a hexadecimal color code
      try
        color = validatecolor(value);
      catch
        error('Nelson:brush:invalidColor', ...
          _('Brush color must be an RGB triplet, a color name or a hexadecimal color code.'));
      end
    end
  end
end
%=============================================================================
