<script setup lang="ts">
const layers = [
  {
    name: "Signal",
    text: "Emails, orders, reviews, support tickets, analytics",
  },
  { name: "Tools", text: "Your codebase, inbox, invoicing, website" },
  {
    name: "Guardrails",
    text: "What it can do alone, what needs your approval, what it must log",
  },
  {
    name: "Verification",
    text: "A human checks only when the stakes are high. Automate the trivial.",
  },
  { name: "Learn", text: "Did it work? Feed the answer back in." },
];
</script>

<template>
  <div class="loop">
    <div
      v-for="(l, i) in layers"
      :key="l.name"
      class="loop-row"
      :class="{ learn: i === layers.length - 1 }"
    >
      <div class="loop-name">{{ l.name }}</div>
      <div class="loop-text">{{ l.text }}</div>
    </div>
    <div class="loop-rail" />
    <div class="loop-rail-label">writes back</div>
  </div>
</template>

<style scoped>
.loop {
  --row: 50px;
  --gap: 10px;
  --rail: 34px;

  position: relative;
  display: flex;
  flex-direction: column;
  gap: var(--gap);
  padding-right: var(--rail);
}

.loop-row {
  position: relative;
  display: grid;
  grid-template-columns: 128px minmax(0, 1fr);
  align-items: center;
  height: var(--row);
  padding: 0 16px;
  border: 1px solid var(--bh-blue);
  border-radius: 12px;
  background: rgba(25, 107, 222, 0.1);
}

.loop-row::after {
  content: "";
  position: absolute;
  right: calc(-1 * var(--rail) + 2px);
  top: 50%;
  width: calc(var(--rail) - 6px);
  height: 2px;
  background: var(--bh-orange);
}

.loop-row:not(.learn)::before {
  content: "";
  position: absolute;
  right: -8px;
  top: 50%;
  margin-top: -5px;
  border-style: solid;
  border-width: 5px 7px 5px 0;
  border-color: transparent var(--bh-orange) transparent transparent;
}

.loop-row.learn {
  border-color: var(--bh-orange);
  background: rgba(255, 119, 23, 0.1);
}

.loop-name {
  font-size: 15px;
  font-weight: 700;
  color: var(--bh-sky);
}

.learn .loop-name {
  color: var(--bh-orange);
}

.loop-text {
  font-size: 15px;
  line-height: 1.3;
  color: #fff;
}

.loop-rail {
  position: absolute;
  right: 2px;
  top: calc(var(--row) / 2);
  bottom: calc(var(--row) / 2);
  width: 2px;
  background: var(--bh-orange);
}

.loop-rail-label {
  position: absolute;
  right: 3px;
  top: 50%;
  transform: translate(50%, -50%) rotate(90deg);
  padding: 0 6px;
  background: var(--bh-navy);
  font-size: 10px;
  font-weight: 700;
  letter-spacing: 0.1em;
  text-transform: uppercase;
  color: var(--bh-orange);
  white-space: nowrap;
}
</style>
