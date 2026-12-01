---
theme: ../../themes/bluehost-ai-tour
title: Becoming AI-Native
info: |
  Main stage talk at the Small Business AI Builder Tour, London,
  1 December 2026. People are the wires that carry information around
  a company. AI replaces the wires, and small businesses are small
  enough to rebuild around it.
mdc: true
duration: 25min
timer: countdown
exportFilename: becoming-ai-native
layout: speaker
name: Ben Bourdin
role: CTO & Co-founder, Superthread
image: /speaker.jpg
---

# Becoming <span class="whitespace-nowrap">AI-Native</span>

How we rebuilt Superthread around AI

<!--
Hello everyone!

Today I'll be talking about becoming AI native and how we rebuilt Superthread around AI.

I assume all of you are here because you are excited about AI and all the possibilities it unlocks.

But there's a question that gets asked less often. Raise your hand if it also makes you feel anxious?

I'm not surprised, there's a lot of anxiety inducing content out there about how far behind you are.

A lot of it is click-bait but there is usually a grain of truth.
-->

---
eyebrow: Becoming AI-native
---

# AI-native: what does it even mean?
## It's about how you work, not what you sell

<Cards>
<Card title="It doesn't mean">

- You have to build AI products
- You have to sell AI to your customers
- A chatbot bolted onto what you already do

</Card>
<Card title="It does mean">

- You are a knowledge worker
- You leverage AI tools
- Built it so AI does real work

</Card>
</Cards>

<!--
Today I'll try to demystify this. I'm here to tell you that, contrary to popular belief, your business can become AI native even if it was started pre-2022 and that just because you start a new company in 2026 it doesn't automatically make you AI native.

Ok so what does AI native actually mean?

It doesn't mean you have to build AI products. An accountant can be AI-native. You just have to be a knowledge worker.

It does mean you're leveraging AI, and you've built the business so they can do real work.
-->

---
eyebrow: About me
class: about
---

# Ben Bourdin
## CTO & Co-founder, Superthread

- **15 years** of engineering at startups
- **1x founding engineer** $0 -> $4M ARR
- **1x founder** CTO at Superthread
- Building **40 apps in 40 days**

<!--
Before we dive in I'll give you a brief overview about me.

I have 15 years of experience working as an engineer in early stage companies. Probably more but after a dozen years you stop bothering to count.

My 2nd job was founding engineer at a startup that grew from pre-product to $4M million in a few years.

For the last five years I've been building my own company as CTO.

I'm also using my AI knowledge and skills to build 40 apps in 40 days. Come and grab me after the talk if you're curious about this.
-->

---
eyebrow: About us
---

# Superthread
## We sell coordination

<div class="milestones">
<div>
<div class="bh-num">01</div>
<div class="when">2021</div>

**Atlassian killer**

Founded before ChatGPT. Jira sucks, so we built project management that's super fast and easy to use.

</div>
<div>
<div class="bh-num">02</div>
<div class="when">2022</div>

**Docs and tasks together**

The plan and the work live in one place.

</div>
<div>
<div class="bh-num">03</div>
<div class="when">2023</div>

**The all-in-one workspace**

Note taking turns every meeting into notes and action items.

</div>
<div>
<div class="bh-num">04</div>
<div class="when">2024</div>

**The AI inflection**

MCP plugs AI straight into Superthread, and agents start picking up work.

</div>
<div class="now">
<div class="bh-num">05</div>
<div class="when">Today</div>

**The coordination layer**

Runs in the background: coordinates tasks, keeps long-term memory and shares knowledge.

</div>
</div>

<!--
Superthread started in 2021, 1 year before ChatGPT came out.

The pitch was simple: everyone hates Jira, so let's build something super fast and easy to use.

Linear beat us to the punch so we added docs to enable better collaboration between product and engineering.

In 23 we added meeting notes and became the 'all in 1 workspace'.

At the end of 2024 AI hit an inflection point. We added MCP so AI could plug straight into Superthread, and agents started doing real work inside it.

Today most of what Superthread does happens in the background: coordinating tasks between agents, keeping long-term memory and sharing knowledge across the team.

Our product exists to move information between people and agents.

I have been very fortunate to build in this space. It's forced me to think deeply about how humans and agents interact in everyday workflows.
-->

---
eyebrow: Superthread on GitHub · April to May, 2022 vs 2026
---

# More shipped. Much faster.
## Same company, same two months of the year, four years apart

<div class="stats">
<div class="stat">
<div class="stat-label">Changes shipped</div>
<div class="stat-then">153</div>
<div class="stat-now">399</div>
<div class="stat-delta">2.6× more</div>
</div>
<div class="stat hot">
<div class="stat-label">Per person</div>
<div class="stat-then">17</div>
<div class="stat-now">80</div>
<div class="stat-delta">4.7× more</div>
</div>
<div class="stat">
<div class="stat-label">Typical time to ship</div>
<div class="stat-then">22.5 hours</div>
<div class="stat-now">2.5h</div>
<div class="stat-delta">9× faster</div>
</div>
</div>

<div class="note mt-10">Merged pull requests across the Superthread GitHub organisation, bots excluded. "Typical time" is the median from opening a change to shipping it.</div>

<!--
I won't spend long here. I just wanted to show you some numbers. These are real numbers we pulled from GitHub. You will have seen this many times. We're a small team so the numbers aren't crazy but the impact is real.

We're shipping nearly 5x more per person 10x faster.
-->

---
layout: section
---

# Flow of information

Knowledge sharing within an organisation

<!--
let's begin with a bit of theory and talk about the flow of information within organisations
-->

---
eyebrow: Flow of information
---

# Why is communication so hard?
## It gets exponentially worse at scale

<div class="meshes mt-2">
<Mesh :n="3" :size="120" />
<Mesh :n="5" :size="140" />
<Mesh :n="10" :size="165" />
<Mesh :n="14" :size="190" highlight />
</div>

<div class="note mt-6 text-center" style="font-size: 14px">Lines = n × (n − 1) ÷ 2</div>

<!--
This is something I used to think about a lot when scaling and structure companies.

Nothing new. If you paid attention to Jeff Bezos, he talks about this a lot.

But it didn't really hit home until I saw this graph.

I mean look at how fast this scales and communication degrades.
-->

---
class: bleed
---

<img src="./assets/org-charts.jpg" class="bleed-img" />

<div class="cite">Comic by Manu Cornet</div>

<!--
So of course we create structures in an attempt to organise the chaos.

You'll likely recognise this comic.

The oldest example are armies, which are traditionally strict hierarchy where information travels along top down.

When Russia invaded Ukraine, decisions went up the chain and orders came back down. Slowly.

Ukraine had spent years moving away from this Soviet hierarchy to what NATO calls mission command: give small units a goal, and let them decide how they get there.

Of course this conflict is extremely complex and nuanced but the general idea is that the units at the edge didn't need to wait for orders.
They had the goal and the same picture as everyone else. They were empowered to make decisions and act quickly.
-->

---
eyebrow: Flow of information
class: westrum
---

# How information flows is your culture
## When someone brings bad news, what happens?

<Cards>
<Card>
<div class="kicker">Pathological</div>

### They shoot the messenger

Bad news gets hidden. When something fails, the hunt is for someone to blame.

</Card>
<Card>
<div class="kicker">Bureaucratic</div>

### They ignore the messenger

Bad news gets filed. When something fails, someone writes a new rule.

</Card>
<Card class="hot">
<div class="kicker">Generative</div>

### They thank the messenger

Bad news travels fast. When something fails, everyone asks what we can learn.

</Card>
</Cards>

<div class="note mt-5">Ron Westrum, <em>A typology of organisation culture</em>, 2004. The DORA research programme (<em>Accelerate</em>, 2018) found generative cultures deliver better software and better company results.</div>

<!--
So the real question you have to ask yourself is: What type of company do you want to be?

This is another famous model by Ron Westrum. He defines 3 types of company, centred around how information travels:
- you can either shoot the messenger, and promote a blame culture.
- you can ignore the messenger and be very bureaucratic, rigid, top-down, process-driven.
- you can thank the messenger, share it company-wide and instill continuous learning.

Google tested it on thousands of real people and found, not surprisingly, that generative companies performed better.

This is really the crux because changing culture is insanely hard. That's why most people say you can't become AI native.
-->

---
layout: section
---

# Replace the wires

AI can carry what the business knows

<!--
Great, theory over. I'll give you the final answer now in 1 sentence.

Once you have a generative culture, AI can replace the wires and amplify the signal.
-->

---
eyebrow: Replace the wires
class: bolted
---

# Most companies bolted AI on
## A few are rebuilding around it

| Bolted on | Built around |
|---|---|
| A chatbot you ask questions | Work keeps moving while you sleep |
| An agent that stops and waits for you | The whole business answers questions |
| 20% faster at the same job | One person does the work of a team |
| **You are the gate** | **The system improves itself** |

<div class="note mt-5">After Tom Bloomfield, Y Combinator</div>

<!--
A lot of companies are bolting-on AI on without re-thinking the culture and how information flows.

It's the lazy, easy thing to do and you will get some improvements. Everyone gets twenty percent faster at the same job.

The problem is that you'll eventually hit a ceiling: You are the gate.

In an AI native company, the system doesn't wait for you to self improve
-->

---
eyebrow: Replace the wires
---

# Intelligence lives in the system, not the hierarchy
## Everyone starts from the same picture

<Cards>
<Card title="In the hierarchy">

What the business knows lives in people's heads.

- It's spread across the team
- The org chart moves it around, one conversation at a time
- The people closest to the customer wait for an answer

</Card>
<Card title="In the system">

What the business knows is written down where AI can read it.

- Every person and agent starts from the same picture
- Everyone knows the goal
- The people closest to the customer act on it, without waiting

</Card>
</Cards>

<!--
To really drill this in, here are more examples of how this materialises and key differences to look out for.

In a normal company, what the business knows is spread across its people and the process.

In the new model, it's all written down where the AI can read it, and every person and every agent has access to it.

Everyone is building and talking about company brain. It's just a database.
-->

---
eyebrow: Replace the wires
---

# Anatomy of an AI loop
## Run the whole loop without a person and your business improves while you sleep

<div class="mt-2">
<Loop />
</div>

<!--
Great so how do you build it?

You need to think about the following layers

- It starts with a signal (email, order, review, etc...)
- Tools can qualify, amplify and act on the signal with extra context, e.g. fetching additional data or filtering noise
- We obviously still need guardrails and an audit trail so it can act independently
- Verification improves the quality and can also act as a final gate when stakes are high

The key is that each layer can be improved and feed back into the system as it runs. It improves over time and can eventually self-improve.
-->

---
eyebrow: Replace the wires
class: loops
---

# Three loops you can run
## Start with a signal you already have

<Cards>
<Card title="Reduce tickets">

Your help page gets better every night.

- Read support emails
- Spots answers that were wrong or missing
- Updates the help page; new policy waits for you

</Card>
<Card title="Triage inbound">

Sort all inbound requests.

- Feature requests inform product directly
- Agents with access to your codebase get fixed automatically
- Alerts and telemetry automatically rolls back bad deploys

</Card>
<Card title="Rote maintenance">

Focus on high-impact work.

- Dependency upgrades
- Security findings
- Code scanner issues
- Error monitoring alerts

</Card>
</Cards>

<!--
Here are 3 concrete examples that we implemented at Superthread.
1. First is quite simple. Looks at support tickets and improves your help pages or site with FAQs
2. A triage agent will be one of the first things you'll need to build
3. Automating rote maintenance will eventually free-up a lot of time
-->

---
layout: section
---

# What's left for people

The work a model can't do

<!--
so what work is left for people?
-->

---
eyebrow: What's left for people
class: edge
---

# People live at the edge
## Everyone connects through the system, not to each other

<div class="edge-body">
<div class="edge-side">
<Mesh :n="14" :size="260" />
</div>
<div class="edge-arrow">→</div>
<div class="edge-side">
<img src="./assets/apple-org.jpg" class="edge-img" />
</div>
</div>

<!--
Turns out Apple from the comic had it correctly.

The dot in the middle is Steve Jobs (not the only company that is run like this; a few others will come to mind).

In an AI-native company, the dot in the middle is the system: all the business knowledge is written down feeding the edges

Karpathy said  "You can't fork classical orgs, like Microsoft, but you'll be able to fork agentic orgs." (Andrej Karpathy, March 2026).
By forking here he means you'll be able to literally copy-paste companies inner workings and knowledge.

What's left for people is what a model can't do: trust, taste, judgement, reading the room, and the calls where the stakes are high.
-->

---
eyebrow: What's left for people
class: roles
---

# New roles for a new way of work
## Boris Cherny's five archetypes on Anthropic's Claude Code team

<Cards>
<Card>
<div class="bh-num">01</div>

**Prototyper**

Comes up with brand new ideas. Most don't ship.

</Card>
<Card>
<div class="bh-num">02</div>

**Builder**

Turns a prototype into a real product, fast.

</Card>
<Card>
<div class="bh-num">03</div>

**Sweeper**

Cleans up, simplifies, removes what's not working.

</Card>
<Card>
<div class="bh-num">04</div>

**Grower**

Iterates on a product until customers love it.

</Card>
<Card>
<div class="bh-num">05</div>

**Maintainer**

Keeps a mature system safe, reliable and fast.

</Card>
</Cards>

<div class="mix">
<div><b>New product</b>Prototypers, builders, sweepers</div>
<div><b>Growing product</b>Builders, sweepers, growers</div>
<div><b>Mature product</b>Sweepers, growers, maintainers</div>
</div>

<!--
We talked about company structure.

Here's an interesting idea from Boris Cherny in how traditional roles will evolve into responsibilities.

Instead of a traditional product, design, engineering split we'll have: prototypers, builder, sweepers, growers and maintainers.

We're already doing a mix of these roles but what will differ is the stage of the work you like to work in (the one you're good at).
-->

---
layout: section
---

# How to get there

Rebuild around it

<!--
so how do we get there?
-->

---
eyebrow: How to get there
---

# Find your stage
## Every stage changes what the people do

<Ladder full />

<!--
Here are the 5 stages we went through at Superthread; and we're still building refining step 5.

- Do the work.
- Build your own.
- Work in public.
- Make informed decisions.
- Set the goal.

Everyone should be moving from doing the work to deciding what the work should be.
-->

---
eyebrow: How to get there
class: legible
---

# Make everything legible
## If it isn't written down, the AI can't see it

<Cards>
<Card title="Record the calls">

Record and transcribe your calls, with permission. It's the cheapest data you'll ever collect.

</Card>
<Card title="Decide in the open">

Make decisions in shared places, not DMs. A decision in a hallway is invisible to the AI.

</Card>
<Card title="Leave a trail">

Every action leaves something written behind: a note, a card, a doc.

</Card>
</Cards>

<!--
We've already discussed this put here it is again simply put.

- Record everything
- Build and decide in public
- Leave a trail

AI only knows what you've written down.
-->

---
eyebrow: How to get there
class: plan
---

# Rebuild doesn't mean starting from scratch
## Four things to start on Monday

<Cards>
<Card>
<div class="bh-num">01</div>

**Spend on AI before your next hire**

Everyone needs access to the right tools.

</Card>
<Card>
<div class="bh-num">02</div>

**Invest in training and culture**

Don't shoot the messenger.

</Card>
<Card>
<div class="bh-num">03</div>

**Everyone builds**

Hands-on work for everyone.

</Card>
<Card>
<div class="bh-num">04</div>

**Own every outcome**

No committees or management.

</Card>
</Cards>

<!--
1: Don't be afraid to go all in. Open-weight models can make this dramatically more affordable.

2: Invest in your people. Promote sharing of information

3: Get everyone building.

4: Every initiative needs one named owner. That's what makes it work: give your people the goal, the context, and the authority to act.
-->

---
layout: end
class: closing
---

# Thank you

<p class="end-sub">If you were starting today, would you build it like this?</p>

## Ben Bourdin

CTO & Co-founder, Superthread<br>
Breakout: *Stop Re-Explaining Yourself*<br>
15:30, Lynn Boardroom

<!--
That's it, thank you!

I'll be hosting a breakout session this afternoon were we'll go deeper on some practical examples mentioned here.

I'll hand over for some Q&A
-->
