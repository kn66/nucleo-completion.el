#!/usr/bin/env bash
set -euo pipefail
pkgid="$(cargo pkgid --package nucleo-completion-module)"
version="${pkgid##*@}"
if [[ -z "$version" || "$version" == "$pkgid" ]]; then
  echo "Could not determine package version from ${pkgid}" >&2
  exit 1
fi
expected_tag="v${version}"
if [[ "${EVENT_NAME:-}" == workflow_dispatch && "$RELEASE_TAG" != "$expected_tag" ]]; then
  echo "Release tag ${RELEASE_TAG} does not match package version ${version}" >&2
  exit 1
fi

if ! grep -Fxq ";; Version: ${version}" nucleo-completion.el; then
  echo "Expected package version ${version} in nucleo-completion.el" >&2
  exit 1
fi
if ! grep -Fxq "(defconst nucleo-completion-required-module-version \"${version}\"" nucleo-completion-loader.el; then
  echo "Expected module version ${version} in nucleo-completion-loader.el" >&2
  exit 1
fi

if [[ -n "${GITHUB_OUTPUT:-}" ]]; then
  echo "release_tag=${expected_tag}" >> "$GITHUB_OUTPUT"
fi
