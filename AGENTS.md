# AGENTS.md - Development Guide

## Commands
- **Build/Run**: `bun run index.ts` (main entry point)
- **Install**: `bun install` (handles dependencies)
- **Single test**: No test framework configured - add `bun test` if needed

## Code Style Guidelines
- **Runtime**: Bun with TypeScript ESNext target
- **Imports**: Use named imports from `@linear/sdk`, explicit module imports
- **Types**: Strict TypeScript enabled, use interface destructuring for clarity
- **Naming**: camelCase for functions/variables, PascalCase for interfaces
- **Async**: Prefer async/await, use Promise.all() for parallel operations
- **Error handling**: Use try/catch, call `process.exit(1)` on errors
- **Environment**: Access via `Bun.env.VARIABLE_NAME`
- **File I/O**: Use `Bun.write()` for output files
- **Formatting**: 2-space indentation, semicolons optional
- **Functions**: Use async functions for API calls, pure functions for transforms

## Architecture
- Single-file TypeScript module fetching Linear issues → JSON output
- Companion Emacs Lisp integration for org-mode export
- No bundler needed - Bun handles native TypeScript execution