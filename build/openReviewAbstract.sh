#!/usr/bin/env bash

# openReviewAbstract.sh: scrape paper metadata from OpenReview
# Author: Gwern Branwen
# Date: 2021-10-12
# When:  Time-stamp: "2022-10-13 11:00:41 gwern"
# License: CC-0
#
# Shell script to scrape paper titles/date/author/abstract (TLDR if exists, then full
# abstract)/keywords from the OpenReview conference website.
#
# Examples:
#
# $ openReviewAbstract.sh 'https://openreview.net/forum?id=BkjLkSqxg'
# LipNet: End-to-End Sentence-level Lipreading
# Yannis M. Assael, Brendan Shillingford, Shimon Whiteson, Nando de Freitas
# 2016-12-16
# LipNet is the first end-to-end sentence-level lipreading model to simultaneously learn spatiotemporal visual features and a sequence model.
# Lipreading is the task of decoding text from the movement of a speaker's mouth. Traditional approaches separated the problem into two stages: designing or learning visual features, and prediction. More recent deep lipreading approaches are end-to-end trainable (Wand et al 2016; Chung & Zisserman 2016a). However, existing work on models trained end-to-end perform only word classification, rather than sentence-level sequence prediction. Studies have shown that human lipreading performance increases for longer words (Easton & Basala, 1982), indicating the importance of features capturing temporal context in an ambiguous communication channel. Motivated by this observation, we present LipNet, a model that maps a variable-length sequence of video frames to text, making use of spatiotemporal convolutions, a recurrent network, and the connectionist temporal classification loss, trained entirely end-to-end. To the best of our knowledge, LipNet is the first end-to-end sentence-level lipreading model that simultaneously learns spatiotemporal visual features and a sequence model. On the GRID corpus, LipNet achieves 95.2% accuracy in sentence-level, overlapped speaker split task, outperforming experienced human lipreaders and the previous 86.4% word-level state-of-the-art accuracy (Gergen et al 2016).
# Computer vision, Deep learning
# $ openReviewAbstract.sh 'https://openreview.net/forum?id=bwq6O4Cwdl'
# How Does SimSiam Avoid Collapse Without Negative Samples? Towards a Unified Understanding of Progress in SSL
# Anonymous
# 2021-10-06
#
# Towards avoiding collapse in self-supervised learning (SSL), contrastive loss is widely used but often requires a large number of negative samples. Without negative samples yet achieving competitive performance one recent work~\cite{chen2021exploring} has attracted significant attention for providing a minimalist simple Siamese (SimSiam) method to avoid collapse. However, the reason for its success remains not fully clear and our investigation starts by revisiting the explanatory claims in the SimSiam. After refuting their claims, we introduce vector decomposition for analyzing the collapse based on the gradient analysis of $l_2$ normalized vector. This yields a unified perspective on how negative samples and SimSiam predictor alleviate collapse and promote dimensional de-correlation. Such a unified perspective comes timely for understanding the recent progress in SSL.
# SimSiam, Negative samples, SSL, Collapse, Covariance
#
# Requires: curl, HTML Tidy, jq

# The backend requests one JSON record. Keep the standalone six-line
# interface for other callers. Unwrap each field independently.
mode=lines
if [[ ${1-} == --json ]]; then mode=json; shift; fi
HTML=$(curl --silent --fail --location "$@") || { echo "openReviewAbstract.sh: download failed: $*" >&2; exit 1; }
JSON=$(printf '%s\n' "$HTML" | tidy -quiet 2>/dev/null | grep --fixed-strings "pageProps")
if [[ -z $JSON ]]; then echo "openReviewAbstract.sh: no 'pageProps' metadata found: $*" >&2; exit 2; fi
note=$(printf '%s\n' "$JSON" | jq -ce '
  def field: if type == "object" then .value else . end;
  .props.pageProps.forumNote | .content as $c |
  {title: ($c.title|field), authors: ($c.authors|field),
   date: (.tmdate / 1000 | strftime("%F")), tldr: ($c."TL;DR"|field),
   abstract: ($c.abstract|field), keywords: ($c.keywords|field)}') || exit 3
if [[ $mode == json ]]; then printf '%s\n' "$note"; exit; fi
printf '%s\n' "$note" | jq -r '
  .title, (.authors|join(", ")), .date, (.tldr // ""), .abstract,
  ((.keywords // [])|join(", ")) | gsub("[\r\n]+"; " ")' |
  sed -e 's/\\mbox{\([[:graph:]]*\)}/\\emph{\1}/g' -e 's/\\citep\?{\([[:graph:]]*\)}/\(\\texttt{\1}\)/g'
