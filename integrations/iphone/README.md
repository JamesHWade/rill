# Save to Rill on an iPhone

A shortcut that puts **Save to Rill** in the iPhone's share sheet. Share a page from Safari, or a link from any app, and Rill keeps it at once and fetches the article itself. It works on an iPad too.

## Set up

1. Turn on captures where Rill runs. Set `RILL_CAPTURE_TOKEN` to a long random value, such as the output of `openssl rand -hex 32`, and restart Rill. If you [run Rill on your Mac](../../docs/deployment/local.md), the setting goes in `~/.rill/rill.env`. The [Chrome extension](../browser/) uses the same token.
2. Copy the token. On a Mac that's signed in to the same Apple account, you can copy it there and paste it on the iPhone:

   ```sh
   sed -n 's/^RILL_CAPTURE_TOKEN=//p' ~/.rill/rill.env | tr -d '\n' | pbcopy
   ```

3. On the iPhone, open [Save to Rill.shortcut](https://github.com/JamesHWade/rill/raw/main/integrations/iphone/Save%20to%20Rill.shortcut) in Safari, open the download and choose to add the shortcut. It asks for two things:
   - The address you open Rill at on this iPhone, such as `https://my-mac.example.ts.net`. Rill has to answer there without a sign-in page in front of it, so with [Rill on your Mac](../../docs/deployment/local.md) use the Tailscale address.
   - The capture token.
4. Share any page and choose **Save to Rill**. The first time, the iPhone asks whether the shortcut may send to your address and show notifications. To keep it near the top of the share sheet, choose **Edit Actions** there and add it to your favorites.

The address and the token are kept in the shortcut, and iCloud copies your shortcuts to your other devices. Don't pass your copy on: anyone who has the token and can reach Rill can add pages to your Library, make Rill fetch a public page, and find out whether an address is in your Library, though they can't read it.

## Save a link

Choose **Share**, then **Save to Rill**. A notification tells you how it went:

- "Saved to Rill": it's in Unread, under **Local captures**.
- "Already in your Library": nothing was added.
- "Invalid capture token.": the token changed. Edit the shortcut and replace it in the second **Text** step.
- Only the words "Save to Rill": something answered, but it wasn't Rill, and nothing was saved. Rill may be restarting, so try again in a minute.

If the iPhone can't reach Rill, it shows its own error and nothing is saved. With Tailscale, check that it's on.

Rill opens the link without your sign-ins. If the site turns it away, the link stays in your Library without text. To get the text, open the page in Chrome on a computer and save it with the [extension](../browser/).

## Make it by hand

If the file doesn't open, make a new shortcut called **Save to Rill** with these steps, and turn on **Show in Share Sheet** in its details:

1. **Get URLs from** Shortcut Input.
2. **Get First Item from** URLs.
3. **Get Contents of** your Rill address followed by `/api/v1/links`. Set the method to POST. Add a header named `Authorization` with the value `Bearer`, a space and your token. Set the request body to JSON with one text field, `url`, and put Item from List in it.
4. **Get Value for** `message` **in** Contents of URL.
5. **Get Value for** `error` **in** Contents of URL. Rill answers with one or the other.
6. **Show Notification** with both Dictionary Values.

## Develop

`build.py` is the shortcut's source. Change it and run `python3 integrations/iphone/build.py` on a Mac to sign the file again. Signing sends the shortcut to Apple, and it contains no address or token.
