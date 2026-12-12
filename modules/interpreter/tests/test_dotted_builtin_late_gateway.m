%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
gateway = modulepath('characters_encoding', 'builtin');
[name, builtins, state] = gatewayinfo(gateway);
asserts.istrue(any(strcmp(builtins, 'nelson.text.internal.base64Encode')));
if strcmp(state, 'loaded')
  removegateway(gateway);
end
restoreGateway = onCleanup(@() addgateway(gateway));
%=============================================================================
% The dotted builtin is unknown when the text is compiled and registered before the call runs.
eval('addgateway(gateway); encoded = char(nelson.text.internal.base64Encode(uint8(''ab'')));');
asserts.isequal(encoded, 'YWI=');
%=============================================================================
removegateway(gateway);
asserts.checkerror('nelson.text.internal.base64Encode(uint8(1));', ...
  sprintf(_('Undefined variable: %s'), 'nelson'));
%=============================================================================
