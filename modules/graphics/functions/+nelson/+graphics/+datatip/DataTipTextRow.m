%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% One row of a data tip: a label, the values it shows (a property name of the
% series, or one value per data point) and their format.
%=============================================================================
classdef DataTipTextRow
  properties
    Label = ''
    Value = ''
    Format = 'auto'
  end
  properties (Hidden)
    % text of each Value element that has no numeric form (datetime, duration, categorical)
    ValueText = {}
  end
  methods
    function obj = DataTipTextRow(label, value, format)
      if nargin < 2
        error('Nelson:dataTipTextRow:notEnoughInputs', _('Not enough input arguments.'));
      end
      obj.Label = label;
      obj.Value = value;
      if nargin > 2
        obj.Format = format;
      end
    end
    function obj = set.Label(obj, value)
      if ~((ischar(value) && (isrow(value) || isempty(value))) || (isstring(value) && isscalar(value)))
        error('Nelson:dataTipTextRow:invalidLabel', ...
          _('Label must be a string scalar or a character vector.'));
      end
      obj.Label = char(value);
    end
    function obj = set.Value(obj, value)
      if isstring(value) && isscalar(value)
        value = char(value);
      end
      if isstruct(value)
        error('Nelson:dataTipTextRow:invalidValue', ...
          _('Value must be a property name, an array of values or a function.'));
      end
      obj.Value = value;
      obj.ValueText = valueText(value);
    end
    function obj = set.Format(obj, value)
      if isstring(value) && isscalar(value)
        value = char(value);
      end
      named = {'auto', 'usd', 'eur', 'gbp', 'jpy', 'percentage', 'degrees'};
      if ~(ischar(value) && isrow(value)) || ~(any(strcmp(value, named)) || contains(value, '%'))
        error('Nelson:dataTipTextRow:invalidFormat', _('Invalid data tip format.'));
      end
      obj.Format = value;
    end
    function disp(obj)
      if ~isscalar(obj)
        fprintf('  %s DataTipTextRow array with properties:\n\n', ...
          strjoin(arrayfun(@num2str, size(obj), 'UniformOutput', false), 'x'));
        fprintf('    Label\n    Value\n    Format\n\n');
        return
      end
      fprintf('  DataTipTextRow with properties:\n\n');
      fprintf('     Label: ''%s''\n', obj.Label);
      if ischar(obj.Value)
        fprintf('     Value: ''%s''\n', obj.Value);
      elseif isa(obj.Value, 'function_handle')
        fprintf('     Value: %s\n', func2str(obj.Value));
      elseif isnumeric(obj.Value) || islogical(obj.Value)
        fprintf('     Value: [%s]\n', strtrim(regexprep(num2str(double(obj.Value(:)')), '\s+', ' ')));
      else
        fprintf('     Value: [%s %s]\n', ...
          strjoin(arrayfun(@num2str, size(obj.Value), 'UniformOutput', false), 'x'), class(obj.Value));
      end
      fprintf('    Format: ''%s''\n\n', obj.Format);
    end
    function display(obj, varargin)
      if nargin > 1 && ischar(varargin{1})
        fprintf('%s = \n\n', varargin{1});
      end
      disp(obj);
    end
  end
end
%=============================================================================
function text = valueText(value)
  text = {};
  if isa(value, 'datetime') || isa(value, 'duration') || isa(value, 'categorical')
    text = string(value);
    text(ismissing(text)) = "";
    text = cellstr(text);
  end
end
%=============================================================================
