# Harnessing Embeddings, LLMs, and Intelligent Orchestrated Systems (HELIOS)

The [Helios R package](https://sourcecode.jnj.com/projects/ITX-ASJ/repos/helios/browse) contains functions for working with generative AI.

## How to install

You can install `Helios` using the `remotes` package:

``` r
install.packages("remotes")
remotes::install_git("https://sourcecode.jnj.com/scm/itx-asj/helios.git")
```

### Keyring

Calling the LLM and embedding model requires the `keyring` package to be installed, with the following keys defined:

-   `genai_gpt4o_endpoint`: The URL for the GPT-4o endpoint.
-   `genai_o3_endpoint`: The URL for the GPT-o3 endpoint (optional).
-   `genai_api_gpt4_key`: The key for using the GPT-4o endpoint.
-   `genai_embed_endpoint`: The URL for the embedding endpoint.
-   `genai_api_embed_key`: The key for the embedding endpoint.

These can be acquired from the [J&J GenAI marketplace](https://genaimarketplace.jnj.com/).

The `decorateAsChatGpt()` and `decorateAsClaude()` functions require the following keyring key:

-   `brave_api_key`: The API key for the Brave search API.

This can be acquired from Martijn Schuemie.

## Package documentation

See the [package website](https://sourcecode.jnj.com/pages/ITX-ASJ/helios/main/browse/).
