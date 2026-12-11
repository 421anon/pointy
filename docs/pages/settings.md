---
description: "Choose the notebook repository and branch, connect model providers, and configure agent chats and related search results."
---

# Settings

Open **Settings** from your account menu in the bottom status bar. If the bar shows no account name, use the cog at its right end. The dialog shows **Loading settings...** while it fetches the current values.

These settings apply to everyone using the instance, not just to the folder or chat you have open. Your host may hide fields it manages for you.

## Repository and providers

**User repo** sets the Git **URL** and **Branch** the notebook reads and writes. Leave them as they are if you only want to change a model. Changing the URL switches the whole notebook to the new repository on its next access; it does not copy your folders or steps there. The backend's existing deploy key must have access to the new repository and permission to push to the branch.

Under **Providers**, use **Add** to give an API endpoint a unique **Name** and a **Base URL**, such as `https://api.example.org/v1`. Models refer to the provider by that name. If you rename or remove it, each model that used it still shows the old name marked **(not in providers)**. Select another provider or turn off that model before saving.

On a saved provider, the **API key** line shows the name of the backend environment variable and whether it is **set** or **not set**. It does not show the key or test whether the provider accepts it. Supply the key separately through your host, not in this form. By default a provider named `lab` uses `POINTY_PROVIDER_LAB_API_KEY`.

![Settings with the notebook URL and branch, a provider's API root, its key status, and unsaved changes.](screenshots/light/settings-repository-providers.png)

## Choosing a chat model

Under **Models**, turn on **Coder**, choose the **Provider** and **Protocol**, and enter the provider's model identifier in **Model**. The coder can handle chat on its own. To send some questions to a second model, configure both **Answerer** and **Router** as well: the router decides which model takes each message. See [Routing messages to the answerer](providers.md#routing-messages-to-the-answerer).

![The Models section with Coder enabled, its provider, protocol, and model selected, and the optional Answerer and Router switched off.](screenshots/light/settings-chat-model.png)

## Enabling related results

For **Related** matches in [step search](search.md) and [chat history](chats.md#searching-chats), turn on **Search** and **Embedding**. Choose the provider and `openai-embeddings` protocol, then enter the embedding model's identifier. Enable **Judge** if you also want a `systemone` model to filter the matches. Ordinary text search needs neither model. See [Semantic search](providers.md#semantic-search) for the limits and thresholds.

![Search settings with the result limit, judge candidate count, and the provider, protocol, and model used for embeddings.](screenshots/light/settings-search.png)

## Saving or discarding changes

Click a section heading to collapse it without changing its values. Turning off its switch is different: it removes the section from your draft. Turning it back on starts with the defaults, not your previous entries. In lists, enter one item per line; in fields such as **Headers**, enter one `key = value` pair per line.

When the footer shows **Unsaved changes**, choose **Save** to apply them or **Close** to discard them. After a successful save the page reloads. New turns and searches use the saved settings without a backend restart.

If a save is refused, the reason appears above **Save** and your edits stay in the form. Correct a field error there and save again. If someone else saved first, note any edits you want to keep, then choose **Reload settings**. It discards your draft and loads the current values so you can reapply your changes without overwriting theirs.
