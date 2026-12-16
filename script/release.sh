#!/usr/bin/env bash
set -euo pipefail

CURRENT_VERSION=$(grep '^version:' package.yaml | sed -E 's/version: //')

if [ "$#" -ne 1 ]; then
    echo "Usage: $0 <major|minor|patch|new-version>" >&2
    echo "Example: $0 patch (0.0.4.1 -> 0.0.4.2), minor (-> 0.0.5.0), major (-> 0.1.0.0)" >&2
    echo "Current version: $CURRENT_VERSION" >&2
    exit 1
fi

IFS=. read -r V1 V2 V3 V4 <<< "$CURRENT_VERSION"
case "$1" in
    major) NEW_VERSION="$V1.$((V2 + 1)).0.0" ;;
    minor) NEW_VERSION="$V1.$V2.$((V3 + 1)).0" ;;
    patch) NEW_VERSION="$V1.$V2.$V3.$((V4 + 1))" ;;
    *) NEW_VERSION="$1" ;;
esac

if ! [[ "$NEW_VERSION" =~ ^[0-9]+\.[0-9]+\.[0-9]+(\.[0-9]+)?$ ]]; then
    echo "Error: Invalid version format '$NEW_VERSION'. Expected: X.Y.Z or X.Y.Z.W" >&2
    exit 1
fi

IMAGE_NAME="ryukzak/wrench"
RELEASE_IMAGE="${IMAGE_NAME}:${NEW_VERSION}"

if [ "$(git symbolic-ref --short HEAD)" != "master" ]; then
    echo "Error: You must be on the master branch to release." >&2
    exit 1
fi

if ! git diff-index --quiet HEAD --; then
    echo "Error: You have uncommitted changes. Please commit or stash them before releasing." >&2
    exit 1
fi

if [ "$(git rev-list --count --left-only HEAD...@{u})" -gt 0 ]; then
    echo "Error: You have unpushed commits. Please push them before releasing." >&2
    exit 1
fi

git fetch

if [ "$(git rev-list --count --left-only @{u}...HEAD)" -gt 0 ]; then
    echo "Error: You have unpulled commits. Please pull them before releasing." >&2
    exit 1
fi

if git rev-parse -q --verify "refs/tags/$NEW_VERSION" >/dev/null; then
    echo "Error: Git tag already exists: $NEW_VERSION" >&2
    exit 1
fi

if docker pull "$RELEASE_IMAGE" >/dev/null 2>&1; then
    echo "Error: Version already exists: $RELEASE_IMAGE" >&2
    exit 1
fi

if ! echo 'FROM scratch' | docker buildx build --platform linux/amd64,linux/arm64 \
        --output type=tar,dest=/dev/null - >/dev/null 2>&1; then
    echo "Error: buildx is not configured for multi-platform build (linux/amd64,linux/arm64)." >&2
    echo "Fix: docker buildx create --name multi --driver docker-container --use" >&2
    exit 1
fi

PUSH_CHECK_TAG="${IMAGE_NAME}:push-check"
if ! echo 'FROM scratch' | docker buildx build --platform linux/amd64 \
        -t "$PUSH_CHECK_TAG" --push - >/dev/null 2>&1; then
    echo "Error: Unable to push to $IMAGE_NAME. Check your Docker registry login/permissions." >&2
    echo "Fix: docker login" >&2
    exit 1
fi

BASE_COMMIT=$(git rev-parse HEAD)

echo "Bumping version: $CURRENT_VERSION -> $NEW_VERSION"
sed -i.bak -E "s/^version: .*/version: $NEW_VERSION/" package.yaml
rm -f package.yaml.bak

make build

git add package.yaml wrench.cabal
git commit -m "chore: release $NEW_VERSION"
git tag -a "$NEW_VERSION" -m "Release $NEW_VERSION"

if ! docker buildx build --platform linux/amd64,linux/arm64 \
        --build-arg GIT_HASH="$(git rev-parse HEAD)" \
        --build-arg GIT_DATE="$(git log HEAD -1 --format=%cd)" \
        -t "$IMAGE_NAME" -t "$RELEASE_IMAGE" --push .; then
    git tag -d "$NEW_VERSION"
    git reset --hard "$BASE_COMMIT"
    echo "Error: Unable to build and push $RELEASE_IMAGE; nothing was pushed to origin." >&2
    exit 1
fi

git push origin master
git push origin "$NEW_VERSION"

echo "Release $NEW_VERSION completed successfully."
