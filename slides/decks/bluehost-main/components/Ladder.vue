<script setup lang="ts">
defineProps<{ current?: number; full?: boolean }>();

const stages = [
  { name: "Co-pilot", you: "Do the work" },
  { name: "Everyone builds", you: "Build your own" },
  { name: "Capture everything", you: "Work in public" },
  { name: "Company brain", you: "Make informed decisions" },
  { name: "Self-improving loops", you: "Set the goal" },
];
</script>

<template>
  <div v-if="full" class="ladder-full">
    <div
      v-for="(s, i) in stages"
      :key="i"
      class="lf-step"
      :style="{ '--rise': `${(stages.length - 1 - i) * 36}px` }"
    >
      <div class="lf-num">{{ String(i + 1).padStart(2, "0") }}</div>
      <div class="lf-name">{{ s.name }}</div>
      <div class="lf-you"><span>You:</span> {{ s.you }}</div>
    </div>
  </div>
  <div v-else class="ladder-mini">
    <div
      v-for="(s, i) in stages"
      :key="i"
      class="lm-step"
      :class="{ past: i + 1 < (current ?? 0), now: i + 1 === current }"
    >
      <span class="lm-num">{{ i + 1 }}</span>
      <span v-if="i + 1 === current" class="lm-name">{{ s.name }}</span>
    </div>
  </div>
</template>

<style scoped>
.ladder-full {
  display: grid;
  grid-template-columns: repeat(5, minmax(0, 1fr));
  gap: 14px;
  align-items: end;
  height: 300px;
}

.lf-step {
  margin-top: var(--rise);
  height: calc(100% - var(--rise));
  border-top: 3px solid var(--bh-blue);
  background: linear-gradient(
    180deg,
    rgba(25, 107, 222, 0.22) 0%,
    rgba(25, 107, 222, 0) 100%
  );
  border-radius: 4px 4px 0 0;
  padding: 12px 14px 0;
  display: flex;
  flex-direction: column;
}

.lf-step:last-child {
  border-top-color: var(--bh-orange);
  background: linear-gradient(
    180deg,
    rgba(255, 119, 23, 0.22) 0%,
    rgba(255, 119, 23, 0) 100%
  );
}

.lf-num {
  font-size: 24px;
  font-weight: 700;
  color: var(--bh-orange);
  line-height: 1.1;
}

.lf-name {
  font-size: 18px;
  font-weight: 600;
  line-height: 1.25;
  color: #fff;
  margin-top: 6px;
  min-height: 46px;
}

.lf-you {
  margin-top: 10px;
  font-size: 15px;
  line-height: 1.3;
  color: var(--bh-mist);
}

.lf-you span {
  display: block;
  font-size: 11px;
  font-weight: 700;
  letter-spacing: 0.08em;
  text-transform: uppercase;
  color: var(--bh-orange);
}

.ladder-mini {
  position: absolute;
  left: 172px;
  right: 35px;
  top: 494px;
  display: flex;
  align-items: center;
  justify-content: flex-end;
  gap: 5px;
}

.lm-step {
  display: flex;
  align-items: center;
  gap: 6px;
  height: 22px;
  min-width: 22px;
  padding: 0 7px;
  border-radius: 999px;
  border: 1px solid var(--bh-slate);
  font-size: 11px;
  font-weight: 600;
  color: var(--bh-slate);
  justify-content: center;
}

.lm-step.past {
  border-color: var(--bh-blue);
  background: var(--bh-blue);
  color: #fff;
}

.lm-step.now {
  border-color: var(--bh-orange);
  background: var(--bh-orange);
  color: var(--bh-navy);
  padding: 0 10px;
}

.lm-name {
  font-weight: 600;
}
</style>
