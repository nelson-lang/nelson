%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef AxesInteraction
  % One interaction of an axes (ax.Interactions): a drag that pans, rotates or
  % zooms into a box, the wheel zoom, the drag of a ruler, the data tips, or the
  % text editing. Kind tells which; Dimensions limits a pan or zoom to some axes
  % and SnapToDataVertex places the data tips on the data points.
  properties
    Dimensions = "xyz"
    SnapToDataVertex = nelson.lang.OnOffSwitchState.on
  end
  properties (Hidden)
    Kind = ''
  end
  methods
    function obj = AxesInteraction(kind, varargin)
      obj.Kind = kind;
      [names, values] = axesInteractionOptions(kind, varargin);
      for k = 1:numel(names)
        obj.(names{k}) = values{k};
      end
    end
    function obj = set.Dimensions(obj, value)
      if ~isempty(obj.Kind) && ~axesInteractionHasDimensions(obj.Kind)
        error('Nelson:graphics:interaction:noDimensions', ...
          'This interaction has no Dimensions property.');
      end
      choices = {'x', 'y', 'z', 'xy', 'yz', 'xz', 'xyz'};
      if ~((ischar(value) && isrow(value)) || (isstring(value) && isscalar(value))) ...
          || ~any(strcmp(char(value), choices))
        error('Nelson:graphics:interaction:invalidDimensions', ...
          'Dimensions must be ''x'', ''y'', ''z'', ''xy'', ''yz'', ''xz'' or ''xyz''.');
      end
      obj.Dimensions = string(value);
    end
    function obj = set.SnapToDataVertex(obj, value)
      if ~isempty(obj.Kind) && ~strcmp(obj.Kind, 'datatip')
        error('Nelson:graphics:interaction:noSnap', ...
          'This interaction has no SnapToDataVertex property.');
      end
      obj.SnapToDataVertex = interactionOptionsOnOff(value, 'SnapToDataVertex');
    end
    function disp(obj)
      if ~isscalar(obj)
        names = arrayfun(@(o) axesInteractionName(o.Kind), obj, 'UniformOutput', false);
        fprintf('  %s interaction array: %s\n\n', ...
          strjoin(arrayfun(@num2str, size(obj), 'UniformOutput', false), 'x'), ...
          strjoin(unique(names(:)', 'stable'), ', '));
        return
      end
      if strcmp(obj.Kind, 'default')
        fprintf('  Default interactions of the axes\n\n');
        return
      end
      fprintf('  %s', axesInteractionName(obj.Kind));
      if axesInteractionHasDimensions(obj.Kind)
        fprintf(' with properties:\n\n    Dimensions: "%s"\n\n', char(obj.Dimensions));
      elseif strcmp(obj.Kind, 'datatip')
        fprintf(' with properties:\n\n    SnapToDataVertex: %s\n\n', char(obj.SnapToDataVertex));
      else
        fprintf(' with no properties.\n\n');
      end
    end
    function display(obj, varargin)
      if nargin > 1 && ischar(varargin{1}) && ~isempty(varargin{1})
        fprintf('%s =\n\n', varargin{1});
      end
      disp(obj);
    end
  end
end
%=============================================================================
