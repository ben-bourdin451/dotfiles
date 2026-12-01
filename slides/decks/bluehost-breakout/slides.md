---
theme: ../../themes/bluehost-ai-tour
title: Stop Re-explaining Yourself
info: |
  Breakout roundtable at the Small Business AI Builder Tour, London,
  1 December 2026. Three short group exercises on agents, skills and loops.
mdc: true
duration: 60min
timer: countdown
exportFilename: stop-re-explaining-yourself
layout: speaker
name: Ben Bourdin
role: CTO & Co-founder, Superthread
image: /speaker.jpg
---

# Stop re-explaining yourself

A hands-on guide to agents, skills and loops

<!--
Welcome!

I hope you've been enjoying the talks and content today.

Today we'll be talking about how to 'stop re-explaining yourself'.

By the end of this session you should walk away with a bunch of ideas and a hands-on guide for agents, skills and loops.

Get into groups of three to five.
(If the room is small, one group is fine and the follow-ups become a conversation)

This isn't a talk.

5 minutes from me, then three exercises.
Each one is 6 minutes in your group, then we hear from each table and I show you how I'd do it. No laptop needed.

Plan:
- 0:00 to 0:05: the problem and the three ways
- 0:05 to 0:20: agents
- 0:20 to 0:35: skills
- 0:35 to 0:50: loops
- 0:50 to 1:00: questions and spare time
-->

---
eyebrow: The problem
---

# Cold starts
## Your agents don't have the right context

<Cards>
<Card title="What you keep re-typing">

Every new chat starts from zero, so you explain the basics again.

- What you sell, and who buys it
- Who you are, your role and responsibilities
- Your prices, and what's negotiable
- How you talk to customers
- The way you like things done
- What you tried last time, and why it didn't work

</Card>
<Card title="What it costs you">

The setup tax adds up faster than you think.

- Ten minutes of setup before every useful answer
- Generic answers that sound like everyone else's
- Drafts you rewrite from scratch anyway
- Eventually you stop asking, and do it yourself

</Card>
</Cards>

<!--
This is what we're going to be solving today

Raise your hand if you've had to give an AI context into your prompts more than once this week? e.g.  "I run a small business that…"

The model isn't the bottleneck. What it knows about you is.

A brilliant new hire with no context still writes a generic email.

This session is about how to write that context down once, so you never have to type it again.
-->

---
eyebrow: Today
---

# Three ways to stop repeating yourself
## Each one removes a different kind of repetition

<Cards>
<Card title="Agents">

Explain yourself once: your business, customers and voice, written down where every task can read it.

- **Stops:** re-explaining who you are
- **Exercise:** 15 minutes

</Card>
<Card title="Skills">

Write the standard down once: a named recipe it follows the same way every time, and improves with your edits.

- **Stops:** re-explaining how you do things
- **Exercise:** 15 minutes

</Card>
<Card title="Loops">

Let it keep going without you: a trigger, a job and a check, so the work happens without you asking.

- **Stops:** remembering to ask
- **Exercise:** 15 minutes

</Card>
</Cards>

<!--
This is what we'll cover today.

[explain slide]

Each one builds on the last: a skill works better when it can read your context, and a loop will re-use 1 or multiple skills.
-->

---
eyebrow: Exercise 1 · Agents
---

# About you
## What would a new shadow need to know from day one?

<Cards>
<Card title="In your group">

Six minutes, then each table shares.

1. List **5 things** they'd need to know about you, your job or your business
2. Compare lists with your group
3. Pick your **top 3** to share

</Card>
<Card title="Pick your level">

Choose the one that matches how you use AI today.

- **Novice:** what did you put in your general instructions and Claude or ChatGPT project?
- **Intermediate:** how do you organise your chats and projects?
- **Advanced:** sketch your context folder: which files, what goes in each, what AGENTS.md says

</Card>
</Cards>

<!--
A "shadow" is someone who follows you around on their first day.

How would you explain your business and what you do to them?

If a table is stuck, ask:
- What do customers ask you every single week?
- What would a new hire get wrong in their first week?
- What do you always add to an AI's first draft?
- What's in your head that isn't written down anywhere?

Nudge them towards facts, rules and tone.

The best answers are usually the unwritten rules, e.g. "never promise a date in the first reply".
-->

---
eyebrow: Exercise 1 · Agents
class: wide-first
---

# Structure your information in one place
## Your own personal wiki your AI reads and writes to

<Cards>
<Card title="Second brain">

Start with empty files, then use the 'work' tab in Claude or ChatGPT

```text
my-business/
├── AGENTS.md       ← read first, every time
├── business.md     ← what you sell, to whom and why
├── product.md      ← split if multiple
├── pricing.md      ← prices, what's negotiable
├── voice-guide.md  ← how you actually write
├── faqs.md         ← what people always ask
├── customers/      ← one note per key client
├── team/           ← boss, direct reports, org structure
└── daily-notes/    ← what happened each day
```

</Card>
<Card title="Your voice">

"Read the last 30 emails I sent to customers, skipping one-liners. Write a voice guide: greetings, sign-offs, tone, words I use, how I say no. Save it as <span class="whitespace-nowrap">voice-guide.md</span>, and **read it before drafting anything for me.**"

- **Why:** it's the gap between "sounds like AI" and "sounds like me"

</Card>
</Cards>

<!--
The folder is the end state after a month. On day one it's empty files, and that's fine.

"Reads and writes to" is the point of the wiki: the AI doesn't just read these files, it keeps them up to date. New client facts go into customers/, each day goes into daily-notes/

The voice guide is the difference between "sounds like AI" and "sounds like me". Tell them to skim it and fix it, because it will sometimes overfit to a couple of emails.
-->

---
eyebrow: Exercise 2 · Skills
---

# Tasks and deliverables
## What is your bread and butter? What does good look like?

<Cards>
<Card title="In your group">

Six minutes, then each table shares.

1. Pick **one task** or deliverable you have to complete regularly
2. Describe the situation in which it comes up
3. Give it a title
4. What does good and bad look like? Describe it as if instructing a junior hire

</Card>
<Card title="Pick your level">

Choose the one that matches how you use AI today.

- **Novice:** a brief description of the task and some examples.
- **Intermediate:** detailed examples with success and failure criteria.
- **Advanced:** how do you run evals and self-improve your skills?

</Card>
</Cards>

<!--
Tasks and deliverables as skills

"Regularly" is loose: anything they've explained more than twice, to a person or to an AI, counts.

Ideas if a table is stuck:
- replying to a refund request
- turning an enquiry into a quote
- writing up a finished job as a case study
- onboarding a new client
- the weekly report for your boss

The title and situation matters: it becomes the "use when" line, which is how the AI decides to reach for this skill
-->

---
eyebrow: Exercise 2 · Skills
---

# Teach your LLM like you would teach a child
## Specific steps, worked examples and grades

<Cards>
<Card title="case-study">

Use when a project is finished and the client is happy.

1. Read voice-guide.md and examples/case-studies/
2. Structure: their problem, what we did, the result in numbers
3. Quote the client in their own words
4. Under 300 words, one photo, one call to action
5. Grade it out of 10 against the examples. Below 8, rewrite before showing me

</Card>
<Card title="Save it while it's fresh">

"We just worked out *\[how I write up a finished job\]* together. **Write it up as a skill** so I never have to explain it again. Make the description say exactly when to use it."

- **When:** right after you've done the job once together or if you know you will have to repeat the work.
- **Where:** Project or user skills.

</Card>
<Card title="Feed your edits back">

"I rewrote your draft. This is closer to what I'd send: *\[paste it\]*. **What would you change about the skill** to account for the differences? Then make those changes."

- **Why:** you're better at editing than at specifying
- **Expect:** version three or four is the good one

</Card>
</Cards>

<!--
Each task is already a skill. All that's missing is saving it as a file.
-->

---
eyebrow: Exercise 3 · Loops
---

# Recurring or forgotten jobs
## Design a job that runs without you asking

<Cards>
<Card title="In your group">

Six minutes, then each table shares.

1. Pick one thing that **slips when you're busy** or that you have to do each week but don't want to
2. **Trigger:** what starts it?
3. **Job:** what does it do?
4. **Write-back:** what does it note down for next time?

</Card>
<Card title="Pick your level">

Choose the one that matches how you use AI today.

- **Novice:** pick a simple recurring task
- **Intermediate:** pick a complex task, touching at least 2 datasources or MCPs
- **Advanced:** a loop with a judge: it scores its own work and stops at a score you set

</Card>
</Cards>

<!--
Let's design some loops together

Triggers
- time
- event, e.g. a new email arriving.

Prompts for anyone stuck:
- what do you do every week but don't want to?
- What falls apart the moment the week gets busy?
- What would you want to be told on a Friday afternoon?

The common failure is a reminder with no write-back: "remind me to post on Instagram".

Push on "what changes as a result?"
-->

---
eyebrow: Exercise 3 · Loops
---

# Four loops to steal
## Set them up as scheduled tasks in Claude or ChatGPT

<Cards>
<Card title="Inbox sweep">

Archive spam and sales pitches. Draft replies for important ones.

- **Trigger:** every weekday at 7am
- **Write-back:** questions it couldn't answer go into faqs.md for me to fill in

</Card>
<Card title="Daily coach">

Read today's transcripts, emails and daily notes. Suggest one or two ways I could have handled things better.

- **Trigger:** every weekday at 6pm
- **Write-back:** coaching notes go into <span class="whitespace-nowrap">daily-notes/</span>, so it spots patterns

</Card>
<Card title="Growth experiments">

Research the market from business.md and customers/. Pick one experiment to run this week, set it up, then report back.

- **Trigger:** every Monday morning
- **Write-back:** results and learnings go into experiments/

</Card>
<Card title="New channels">

Compare our analytics and best channels with our ideal customer. Suggest one channel or audience we're missing.

- **Trigger:** first Monday of the month
- **Write-back:** the idea joins experiments/ to be tested

</Card>
</Cards>

<!--
Here are 4 loops you can steal.

[slides]

You stop being the person who prompts, and become the person who decides what "done" means.

Most need connectors for email, calendar or analytics. Without them, the loop can suggest but can't act or measure

For advanced groups: any of these can take a judge and a stop. For example, end the growth experiment early if it isn't working by Wednesday.
-->

---
layout: end
---

# Thank you

## Ben Bourdin

linkedin.com/in/ben-bourdin<br>
x.com/ben_bourdin

<!--
Thank everyone for coming. Point at the two links: connect on LinkedIn or message on X if they want the slides.

I'll be hanging around until 5.30 if anyone wants to chat.
-->
