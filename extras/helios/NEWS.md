Helios 1.1.0
============

Changes:

1. Added `chat_jnj_gemini()` to support J&J's Gemini API.

Bugfixes:

2. Fixed error with  `chat_jnj_bedrock` caused by `S7` version 1.0.0.


Helios 1.0.1
============

Bugfixes:

1. Fixed `chat_jnj_bedrock`'s `get_cost()` function, and updated to `ellmer` 0.5.0 (now required).


Helios 1.0.0
============

Changes:

1 Deprecating `getLlmResponse()`. Users should use the `ellmer` package instead.

2.Adding `chat_jnj_bedrock()` to add `ellmer` support for J&J's Bedrock API (Anthropic models).

3.Adding `decorateAsChatGpt()` and `decorateAsClaude()` to emulate popular chatbots, including web search.


Helios 0.4.0
============

Changes:

1. Adding o3 as LLM. See `model` argument of `getLlmResponse()`.


Helios 0.3.0
============

Changes:

1. Setting LLM temperature to 0. Removing `top_p `argument.

2. Adding the `computeSimilarity()` function.



Helios 0.2.1
============

Changes:

1. Minor tweaks to text search (in hybrid mode).

Helios 0.2.0
============

Changes:

1. Adding hybrid search to `findConcepts()`, setting as default.


Helios 0.1.0
============

Changes:

1. Adding functions for searching the OHDSI Vocabulary using embedding vector search: `connectToVocabServer()`, `findConcepts()`, and `findSimilarConcepts`. This assumes the Vocab vector store has been created using https://github.com/schuemie/OhdsiVocabVectorStore.


Helios 0.0.3
============

Changes:

1. Setting temperature and top P low in `getLlmResponse()`

Helios 0.0.2
============

Bugfixes:

1.  Removing garbage at end of LLM API response that sometimes is added and caused 'trailing garbage' error.

Helios 0.0.1
============

Initial version