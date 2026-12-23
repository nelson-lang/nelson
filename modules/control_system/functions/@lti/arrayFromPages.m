%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = arrayFromPages(className, args)
  % one model for each page of the arguments
  sz = [1, 1];
  for k = 1:numel(args)
    current = pageSize(args{k});
    if prod(current) > 1
      if prod(sz) > 1 && ~isequal(sz, current)
        error('Nelson:control_system:modelArrayDimensions', 'The dimensions of the model arrays must agree.');
      end
      sz = current;
    end
  end
  models = cell(sz);
  for k = 1:numel(models)
    pages = args;
    for j = 1:numel(args)
      pages{j} = lti.pageOf(args{j}, k);
    end
    models{k} = feval(className, pages{:});
  end
  sys = lti.arrayOfModels(models);
end
%=============================================================================
function sz = pageSize(value)
  sz = size(value);
  sz = [sz(3:end), 1, 1];
  sz = sz(1:max(2, numel(sz) - 2));
end
%=============================================================================
