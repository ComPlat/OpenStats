#!/bin/bash
set -e

TAG=${1:?usage: ./push2docker.sh v1.3}

docker build -t konradkraemer/openstats:$TAG -t konradkraemer/openstats:latest .
# docker build --no-cache -t konradkraemer/openstats:$TAG -t konradkraemer/openstats:latest .

docker push konradkraemer/openstats:$TAG
docker push konradkraemer/openstats:latest
