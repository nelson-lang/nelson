%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function displayFooter(sys, continuousText, discreteText)
  % name, sample time and type of a model
  if ~isempty(sys.Name)
    disp(sprintf(_('Name: %s'), sys.Name));
  end
  if isstatic(sys) && ~lti.hasChannelDelay(sys)
    disp(_('Static gain.'));
  elseif sys.Ts ~= 0
    if sys.Ts < 0
      period = _('unspecified');
    else
      period = sprintf('%.5g %s', sys.Ts, sys.TimeUnit);
    end
    disp(sprintf(_('Sample time: %s'), period));
    disp(discreteText);
  else
    disp(continuousText);
  end
  if isequal(size(sys), [1 1])
    displayModelProperties(sys, '');
  end
end
%=============================================================================
