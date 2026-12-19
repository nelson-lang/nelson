%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [breaks, coefs, pieces, order, dim] = unmkpp(pp)
  narginchk(1, 1);
  nargoutchk(0, 5);
  fields = {'form', 'breaks', 'coefs', 'pieces', 'order', 'dim'};
  if ~isstruct(pp) || ~isscalar(pp) || ~all(isfield(pp, fields)) ...
      || ~ischar(pp.form) || ~isequal(pp.form, 'pp')
    error('Nelson:unmkpp:invalidStructure', _('Piecewise polynomial structure expected.'));
  end
  breaks = pp.breaks;
  coefs = pp.coefs;
  pieces = pp.pieces;
  order = pp.order;
  dim = pp.dim;
end
%=============================================================================
