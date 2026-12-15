%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
% SPDX-License-Identifier: LGPL-3.0-or-later
%=============================================================================
if isempty(which('jsondecode'))
  addmodule(fullfile(nelsonroot(), 'modules', 'json'), 'json');
end
if isempty(which('rng'))
  addmodule(fullfile(nelsonroot(), 'modules', 'random'), 'random');
end
if isempty(which('unicode2native'))
  addmodule(fullfile(nelsonroot(), 'modules', 'characters_encoding'), 'characters_encoding');
end
folder = fullfile(modulepath('interpreter', 'tests'), 'ast_contract');
addpath(folder);
cleanup = onCleanup(@() rmpath(folder));
validate_ast_contract();
fuzz_ast_contract(20261215, 20);
