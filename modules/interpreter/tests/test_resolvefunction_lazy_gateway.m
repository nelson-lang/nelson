%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
if ~(strcmp(getenv('NELSON_PORTABLE_TEST_RUN'), '1') || iswasm())
  gateway = modulepath('time', 'builtin');
  [~, ~, state] = gatewayinfo(gateway);
  if strcmp(state, 'loaded')
    removegateway(gateway);
  end
  try
    addgateway(gateway);
    [~, builtins, state] = gatewayinfo(gateway);
    assert_isequal(state, 'lazy');
    assert_istrue(any(strcmp(builtins, 'now')));
    resolution = nelson.introspection.resolvefunction('now');
    assert_isequal(resolution.Status, 'resolved');
    assert_isequal(resolution.Kind, 'builtin');
    assert_isequal(resolution.InputArity, int32(0));
    assert_isequal(resolution.OutputArity, int32(1));
    metadata = metafunction('now');
    assert_isequal(metadata.Signature.Coverage, 'partial');
    assert_isequal(metadata.Signature.InputArity, int32(0));
    assert_isequal(metadata.Signature.OutputArity, int32(1));
    [~, ~, state] = gatewayinfo(gateway);
    assert_isequal(state, 'lazy');
    removegateway(gateway);
  catch caught
    removegateway(gateway);
    addgateway(gateway);
    rethrow(caught);
  end
  addgateway(gateway);
end
