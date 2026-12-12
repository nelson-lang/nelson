%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function removeStyle(t, orderNumbers)
  % removeStyle(t) removes every style of the table.
  % removeStyle(t, orderNumbers) removes the given rows of StyleConfigurations.
  narginchk(1, 2);
  nargoutchk(0, 0);
  if ~(isscalar(t) && isgraphics(t, 'uitable'))
    error('Nelson:removeStyle:uitableExpected', 'A uitable handle is expected.');
  end
  [targets, indices, styles] = uitableStyleEntries(t);
  if nargin == 1
    keep = false(numel(targets), 1);
  else
    if ~(isnumeric(orderNumbers) && isreal(orderNumbers) && isvector(orderNumbers) && ~isempty(orderNumbers) && ...
      all(orderNumbers >= 1) && all(orderNumbers == fix(orderNumbers)))
      error('Nelson:removeStyle:invalidOrderNumber', 'Style order numbers must be positive integers.');
    end
    if any(orderNumbers > numel(targets))
      error('Nelson:removeStyle:orderNumberOutOfRange', 'Style order number exceeds the number of styles.');
    end
    keep = true(numel(targets), 1);
    keep(orderNumbers) = false;
  end
  nelson.graphics.internal.uitableStyleConfigurations(t, uitableStyleTable(targets(keep), indices(keep), styles(keep)));
end
%=============================================================================
