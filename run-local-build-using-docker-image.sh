#!/bin/bash
docker build --build-arg NON_ROOT_USER=true --build-arg USERNAME=myuser --build-arg USERID=1000 -t asn1scc .
docker volume rm asn1scc_workdir
docker volume create asn1scc_workdir
branch=$(git rev-parse --abbrev-ref HEAD) || exit 1
docker run -ti --rm -v "$PWD:/app" -v asn1scc_workdir:/workdir asn1scc bash ./local-build.sh "$branch"
