import { dotnet } from './_framework/dotnet.js';
import * as check from './check.js';

const { setModuleImports, runMain } = await dotnet.withDiagnosticTracing(false).create();
setModuleImports('check.js', { ...check });
await runMain();
