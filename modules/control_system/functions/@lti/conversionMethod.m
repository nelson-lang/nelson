%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [method, w0, options] = conversionMethod(args, isDiscretization)
  % first letter of the method, the prewarp frequency, and the other options
  position = 2 + isDiscretization;
  w0 = 0;
  method = 'Z';
  options = struct('DelayModeling', 'delay', 'FitOrder', 'auto', 'ThiranOrder', 0);
  if isDiscretization && numel(args) == position && isa(args{position}, 'c2dOptions')
    options = args{position};
    method = toupper(options.Method(1));
    checkNotDamped(method);
    if method == 'T' && options.PrewarpFrequency > 0
      method = 'P';
      w0 = options.PrewarpFrequency;
    end
    return
  end
  if numel(args) >= position
    method = toupper(convertStringsToChars(args{position}));
    if ~ischar(method) || isempty(method) || ~contains(method(1), {'Z', 'F', 'I', 'P', 'T', 'M', 'L', 'D'}) ...
        || (contains(method(1), {'I', 'L', 'D'}) && ~isDiscretization)
      error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', 3, 'valid method');
    end
    method = method(1);
    checkNotDamped(method);
  end
  if numel(args) <= position
    return
  end
  if method ~= 'P'
    error('Nelson:control_system:prewarpMethodExpected', ...
      'Wrong value for #%d argument: ''prewarp'' method expected.', position);
  end
  position = position + 1;
  w0 = args{position};
  mustBeNumeric(w0, position);
  if ~isscalar(w0)
    error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', position, 'scalar');
  end
  mustBePositive(w0, position);
  mustBeFinite(w0, position);
end
%=============================================================================
function checkNotDamped(method)
  if method == 'D'
    error('Nelson:control_system:dampedMethod', ...
      'The method ''damped'' is reserved for sparse models. Use ''tustin'' for this model.');
  end
end
%=============================================================================
