# Calendar import preferences

When importing calendar events into `/Users/pol/org/schedule.org` or
`/Users/pol/org/schedule.org_archive`, exclude these exact Google Calendar
titles (preserve emoji, punctuation, prefixes, and capitalization):

- `▲ Team Meditation with Jeremy (AM Session)`
- `▲ Team Meditation with Jeremy (PM Session)`
- `❇️ Body Doubling: Working Session`
- `[Weekly] Submit your Athena 5x5`
- `DD: Weekly Office Hours (Optional)`
- `[Quick and Zoom] Demo Days`
- `[Zoom] CEO Fireside Chat`
- `Make sure forecast and PG are done`
- `Company All Hands`
- `DNB`
- `Prep (ok to book important meetings)`
- `▵ Startup Dig Deep ▵`

These are the user's standing exclusions for both direct imports and calendar
sync. The Emacs org-gcal fetch filter in `.emacs.d/init.el` implements them too.
