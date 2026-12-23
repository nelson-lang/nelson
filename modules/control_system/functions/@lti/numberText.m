%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function txt = numberText(value, precision)
  % short text of a number: 1e06 instead of 1e+06, (1+2i) for a complex number
  if imag(value) ~= 0
    imaginary = lti.numberText(imag(value), precision);
    if imag(value) > 0
      imaginary = ['+', imaginary];
    end
    txt = ['(', lti.numberText(real(value), precision), imaginary, 'i)'];
  else
    txt = strrep(sprintf(['%.', int2str(precision), 'g'], real(value)), 'e+', 'e');
  end
end
%=============================================================================
