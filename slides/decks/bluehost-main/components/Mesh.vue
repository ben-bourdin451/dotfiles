<script setup lang="ts">
import { computed } from 'vue'

const props = withDefaults(defineProps<{ n: number, size?: number, highlight?: boolean }>(), { size: 150 })

const r = computed(() => props.size / 2 - 8)
const nodes = computed(() => Array.from({ length: props.n }, (_, i) => {
  const a = -Math.PI / 2 + (2 * Math.PI * i) / props.n
  return { x: props.size / 2 + r.value * Math.cos(a), y: props.size / 2 + r.value * Math.sin(a) }
}))
const edges = computed(() => nodes.value.flatMap((a, i) => nodes.value.slice(i + 1).map(b => ({ a, b }))))
</script>

<template>
  <div class="mesh" :class="{ 'mesh-hot': highlight }">
    <svg :width="size" :height="size" :viewBox="`0 0 ${size} ${size}`">
      <line v-for="(e, i) in edges" :key="i" :x1="e.a.x" :y1="e.a.y" :x2="e.b.x" :y2="e.b.y" />
      <circle v-for="(p, i) in nodes" :key="`n${i}`" :cx="p.x" :cy="p.y" r="4.5" />
    </svg>
    <div class="mesh-label"><b>{{ n }}</b> people</div>
    <div class="mesh-lines">{{ edges.length }} lines</div>
  </div>
</template>

<style scoped>
.mesh {
  display: flex;
  flex-direction: column;
  align-items: center;
}

.mesh line {
  stroke: var(--bh-sky);
  stroke-width: 1;
  opacity: 0.55;
}

.mesh circle {
  fill: #fff;
}

.mesh-hot line {
  stroke: var(--bh-orange);
  opacity: 0.7;
}

.mesh-label {
  margin-top: 10px;
  font-size: 15px;
  color: var(--bh-mist);
}

.mesh-lines {
  font-size: 22px;
  font-weight: 700;
  color: var(--bh-sky);
}

.mesh-hot .mesh-lines {
  color: var(--bh-orange);
}
</style>
