%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef uistyle
  % Style applied to parts of a uitable with addStyle. An empty property
  % leaves the table's own value in place.
  properties
    BackgroundColor = []
    FontColor = []
    FontWeight = ''
    FontAngle = ''
    FontName = ''
    HorizontalAlignment = ''
    HorizontalClipping = ''
    IconAlignment = ''
    Interpreter = ''
    Icon = ''
  end
  methods
    function obj = uistyle(varargin)
      if nargin == 1 && isstruct(varargin{1}) && isscalar(varargin{1})
        varargin = namedargs2cell(varargin{1});
      end
      if mod(numel(varargin), 2) ~= 0
        error('Nelson:uistyle:pairsExpected', 'Property name and value pairs expected.');
      end
      names = properties(obj);
      for k = 1:2:numel(varargin)
        name = varargin{k};
        if ~((ischar(name) && isrow(name)) || isStringScalar(name))
          error('Nelson:uistyle:pairsExpected', 'Property name and value pairs expected.');
        end
        match = strcmpi(names, char(name));
        if ~any(match)
          error('Nelson:uistyle:unknownProperty', 'Unknown uistyle property: %s.', char(name));
        end
        obj.(names{match}) = varargin{k + 1};
      end
    end
    %=========================================================================
    function obj = set.BackgroundColor(obj, value)
      obj.BackgroundColor = uistyle.checkColor(value);
    end
    %=========================================================================
    function obj = set.FontColor(obj, value)
      obj.FontColor = uistyle.checkColor(value);
    end
    %=========================================================================
    function obj = set.FontWeight(obj, value)
      value = uistyle.checkOption(value, {'normal', 'bold'});
      if isempty(value) && ~ischar(value)
        error('Nelson:uistyle:invalidFontWeight', 'FontWeight must be ''normal'', ''bold'' or ''''.');
      end
      obj.FontWeight = value;
    end
    %=========================================================================
    function obj = set.FontAngle(obj, value)
      value = uistyle.checkOption(value, {'normal', 'italic'});
      if isempty(value) && ~ischar(value)
        error('Nelson:uistyle:invalidFontAngle', 'FontAngle must be ''normal'', ''italic'' or ''''.');
      end
      obj.FontAngle = value;
    end
    %=========================================================================
    function obj = set.FontName(obj, value)
      if isStringScalar(value)
        value = char(value);
      end
      if isempty(value) && (ischar(value) || isnumeric(value))
        value = '';
      end
      if ~ischar(value) || (~isempty(value) && ~isrow(value))
        error('Nelson:uistyle:invalidFontName', 'FontName must be a text or ''''.');
      end
      obj.FontName = value;
    end
    %=========================================================================
    function obj = set.HorizontalAlignment(obj, value)
      value = uistyle.checkOption(value, {'left', 'center', 'right'});
      if isempty(value) && ~ischar(value)
        error('Nelson:uistyle:invalidHorizontalAlignment', ...
          'HorizontalAlignment must be ''left'', ''center'', ''right'' or ''''.');
      end
      obj.HorizontalAlignment = value;
    end
    %=========================================================================
    function obj = set.HorizontalClipping(obj, value)
      value = uistyle.checkOption(value, {'left', 'right'});
      if isempty(value) && ~ischar(value)
        error('Nelson:uistyle:invalidHorizontalClipping', 'HorizontalClipping must be ''left'', ''right'' or ''''.');
      end
      obj.HorizontalClipping = value;
    end
    %=========================================================================
    function obj = set.IconAlignment(obj, value)
      value = uistyle.checkOption(value, {'left', 'center', 'right', 'leftmargin', 'rightmargin'});
      if isempty(value) && ~ischar(value)
        error('Nelson:uistyle:invalidIconAlignment', ...
          'IconAlignment must be ''left'', ''center'', ''right'', ''leftmargin'', ''rightmargin'' or ''''.');
      end
      obj.IconAlignment = value;
    end
    %=========================================================================
    function obj = set.Interpreter(obj, value)
      value = uistyle.checkOption(value, {'none', 'html', 'latex', 'tex'});
      if isempty(value) && ~ischar(value)
        error('Nelson:uistyle:invalidInterpreter', ...
          'Interpreter must be ''none'', ''html'', ''latex'', ''tex'' or ''''.');
      end
      obj.Interpreter = value;
    end
    %=========================================================================
    function obj = set.Icon(obj, value)
      if isStringScalar(value)
        value = char(value);
      end
      if isempty(value) && ~ischar(value) && ~isnumeric(value)
        error('Nelson:uistyle:invalidIcon', 'Icon must be a file name, an image array or ''''.');
      end
      if isempty(value)
        value = '';
      end
      obj.Icon = value;
    end
    %=========================================================================
    function display(obj, name)
      if nargin < 2 || isempty(name)
        name = inputname(1);
      end
      if isempty(name)
        name = 'ans';
      end
      fmt = format();
      if strcmp(fmt.LineSpacing, 'loose')
        fprintf('%s = \n\n', name);
      else
        fprintf('%s = \n', name);
      end
      disp(obj);
    end
    %=========================================================================
    function disp(obj)
      if ~isscalar(obj)
        fprintf('  %s uistyle array\n', strjoin(arrayfun(@num2str, size(obj), 'UniformOutput', false), 'x'));
        return
      end
      names = properties(obj);
      shown = names;
      used = cellfun(@(name) ~isempty(obj.(name)), names);
      if any(used)
        shown = names(used);
      end
      width = max(cellfun(@numel, shown));
      fprintf('  uistyle with properties:\n\n');
      for k = 1:numel(shown)
        value = obj.(shown{k});
        if ischar(value)
          text = ['''', value, ''''];
        else
          text = mat2str(value, 4);
        end
        fprintf('    %s: %s\n', [blanks(width - numel(shown{k})), shown{k}], text);
      end
      fprintf('\n');
    end
  end
  %===========================================================================
  methods (Static, Hidden)
    function rgb = checkColor(value)
      if isempty(value) && (isnumeric(value) || ischar(value))
        rgb = [];
        return
      end
      try
        rgb = double(validatecolor(value));
      catch
        error('Nelson:uistyle:invalidColor', 'Color must be an RGB triplet, a hexadecimal code, a color name or [].');
      end
      if ~isequal(size(rgb), [1 3])
        error('Nelson:uistyle:invalidColor', 'Color must be an RGB triplet, a hexadecimal code, a color name or [].');
      end
    end
    %=========================================================================
    function value = checkOption(value, choices)
      % Returns the matching choice in lower case, '' for an empty text,
      % and [] when the value is not one of the choices.
      if isStringScalar(value)
        value = char(value);
      end
      if ischar(value) && isempty(value)
        value = '';
        return
      end
      if ischar(value) && isrow(value)
        match = strcmpi(choices, value);
        if any(match)
          value = choices{match};
          return
        end
      end
      value = [];
    end
  end
end
%=============================================================================
