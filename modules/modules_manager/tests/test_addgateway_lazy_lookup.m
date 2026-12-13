%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
skip_testsuite((strcmp(getenv('NELSON_PORTABLE_TEST_RUN'), '1') || iswasm()), ...
  'Dynamic gateway loading is not available in the static portable runtime.');
%=============================================================================
% a lookup keeps the definitions of a lazy gateway: loading or removing it must drop them
gateway_path = modulepath('polynomial_functions', 'builtin');
removegateway(gateway_path);
addgateway(gateway_path, 'auto');
[~, ~, state] = gatewayinfo(gateway_path);
if strcmp(state, 'lazy')
  asserts.isequal(nargin('roots'), 1);
  addgateway(gateway_path, 'loaded');
  [~, ~, state] = gatewayinfo(gateway_path);
  asserts.isequal(state, 'loaded');
  asserts.isequal(nargin('roots'), 1);
  asserts.isequal(roots([1 -3 2]), [2; 1]);
end
%=============================================================================
removegateway(gateway_path);
addgateway(gateway_path, 'auto');
[~, ~, state] = gatewayinfo(gateway_path);
if strcmp(state, 'lazy')
  asserts.isequal(nargin('roots'), 1);
  removegateway(gateway_path);
  asserts.checkerror('nargin(''roots'');', _('Function not found.'), 'Nelson:core:functionNotFound');
  addgateway(gateway_path, 'auto');
  asserts.isequal(roots([1 -3 2]), [2; 1]);
end
%=============================================================================
