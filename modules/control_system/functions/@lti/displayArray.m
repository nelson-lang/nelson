%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function displayArray(sys, name)
  % each model of the array, then its type
  models = sys.ModelsValue;
  positions = cell(1, ndims(models));
  for k = 1:numel(models)
    [positions{:}] = ind2sub(size(models), k);
    label = [name, '(:,:,', strjoin(cellfun(@int2str, positions, 'UniformOutput', false), ','), ')'];
    display(models{k}, label, false);
  end
  if sys.Ts > 0
    disp(sprintf(_('Sample time: %s'), sprintf('%.5g %s', sys.Ts, sys.TimeUnit)));
  elseif sys.Ts < 0
    disp(sprintf(_('Sample time: %s'), _('unspecified')));
  end
  dimensions = strjoin(arrayfun(@int2str, size(models), 'UniformOutput', false), 'x');
  disp(sprintf(description(sys), dimensions));
  displayModelProperties(sys, '');
end
%=============================================================================
function text = description(sys)
  if isstatic(sys)
    text = _('%s array of static gains.');
  elseif isa(sys, 'frd')
    text = _('%s array of continuous-time frequency responses.');
    if sys.Ts ~= 0
      text = _('%s array of discrete-time frequency responses.');
    end
  elseif isa(sys, 'ss')
    text = _('%s array of continuous-time state-space models.');
    if sys.Ts ~= 0
      text = _('%s array of discrete-time state-space models.');
    end
  elseif isa(sys, 'zpk')
    text = _('%s array of continuous-time zero/pole/gain models.');
    if sys.Ts ~= 0
      text = _('%s array of discrete-time zero/pole/gain models.');
    end
  else
    text = _('%s array of continuous-time transfer functions.');
    if sys.Ts ~= 0
      text = _('%s array of discrete-time transfer functions.');
    end
  end
end
%=============================================================================
