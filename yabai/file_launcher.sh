#!/usr/bin/env bash

cat ~/.cache/file_index | choose | xargs -I {} open "{}"
