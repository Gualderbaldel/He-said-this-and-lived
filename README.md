# He-said-this-and-lived
Consulting project for local paramedical service

## Sebastian's work:

### SP_EDA:
Exactly what it sounds like, I looked at call frequency over the months and seasons mainly. I looked at call volume by dispatch reason and symptom and also did preliminary call duration exploration.

### Data setup:
I made this to be some sort of pipeline that could merge in new data to a master dataset that had a lot of valuable classifications on it via local llm. It didn't really work out because left joining on this data was very very difficult and frustrating.

### Calendars:
I looked at the spread of call volume on a calendar for: overall calls, mutual aid pickups, turnover, overlaps, and transfers. 

### Patient second call:
I looked at how many patients returned and how long it would take them to return and if patients would return for the same reasons. I abandoned this because really not a lot of people return, and if they do it's a while later. There are only a few people who have more than 3-4 calls from 2021-2026. Also trying to segment based on returning in X days and if a patient returned for a specific reason led to very low n values so it seemed futile.

### Narratives:
Not much to visualize here but this is where I classified calls into CANCELLED, TURNED OVER, and ENGAGED NORMALLY (with local LLM). This was mostly to understand and trust the data more, there's not much utility here for BRS.

### Time distributions
This is where I went in depth on assessing what made some calls take longer than others (explaining the two humps in the distribution). When I figured out that it was 100% driven by destination location, I explored turnover and overlap rates based on location.

### Cancellations
Redundant work. I did what I thought I was gonna do here in calendars.

# brs-dashboard
This was the deliverable I (Sebastian) made for BRS. It is a dashboard that shows some interesting summary statistics, some call volume visuals, some interactive call duration distribution and destination volume interactive plots. There are some statistical tests that might come in handy for BRS (maybe). There is a map that is powered by the VT e911 address directory (addresses that don't have a given NEMSIS gps location are looked up in the directory in order to find gps coordinates). This directory is PUBLICLY AVAILABLE, so I've added it here for ease of access. What I haven't added is the lookup file that a script in the app directory generates. To generate the lookup file, you need to have access to the BRS data. This is why all of my work is here, because it is pretty useless without having the dataset, which is not here (because HIPPA). But basically, it shows where the calls have been at. There's also an event lookup module that may give BRS some ease with seeing specific events. I'm not really sure what they have as a part of their operations already but if they don't already have something like this, maybe it'll be useful. There's also a data quality part, where BRS can see what type of data they are missing the most. AI (super intelligence) was harmed in the making of this. There are still many use cases to be considered here, so there could be a lot of work to be done! If this is something that BRS would care to use, I would be more than happy to continue working with them in order to make them a product that works for them!
