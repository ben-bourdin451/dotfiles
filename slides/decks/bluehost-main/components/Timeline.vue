<script setup lang="ts">
import { onMounted, reactive, ref } from 'vue'

type Event = { id: string, at: number, what: string, when?: string, stage?: number }
type Slot = { level: number, right: boolean }

const WIDTH = 891
const HEIGHT = 340
const LINE = 216
const STEP = 23
const GAP = 10
const PAD = 10
const MARGIN = 5

const YEAR_WIDTHS: [number, number][] = [
  [2021.4, 0], [2022, 80], [2023, 230], [2024, 340], [2025, 540], [2026, 760], [2026.6, WIDTH],
]

function x(at: number) {
  const i = YEAR_WIDTHS.findIndex(([y]) => y > at)
  const [y0, x0] = YEAR_WIDTHS[i - 1]
  const [y1, x1] = YEAR_WIDTHS[i]
  return x0 + ((at - y0) / (y1 - y0)) * (x1 - x0)
}

const us: Event[] = [
  { id: 'u1', at: 2021.85, what: 'Superthread founded' },
  { id: 'u2', at: 2022.55, what: '10 engineers' },
  { id: 'u3', at: 2022.97, what: 'Co-pilot', stage: 1 },
  { id: 'u4', at: 2023.5, what: '20× engineer', stage: 2 },
  { id: 'u5', at: 2024.45, what: 'Everyone uses AI', stage: 3 },
  { id: 'u6', at: 2024.8, what: 'Note taking ships', stage: 4 },
  { id: 'u7', at: 2024.98, what: '100× engineering', stage: 5 },
  { id: 'u8', at: 2025.25, what: 'Everyone builds', stage: 6 },
  { id: 'u9', at: 2025.5, what: 'Data intelligence', stage: 7 },
  { id: 'u10', at: 2026.1, what: 'Shared context and skills', stage: 8 },
  { id: 'u11', at: 2026.25, what: 'Agent platform', stage: 9 },
]

const world: Event[] = [
  { id: 'w1', at: 2021.45, when: 'Jun', what: 'GitHub Copilot preview' },
  { id: 'w2', at: 2022.42, when: 'Jun', what: 'GitHub Copilot launches' },
  { id: 'w3', at: 2022.91, when: 'Nov', what: 'ChatGPT' },
  { id: 'w4', at: 2023.22, when: 'Mar', what: 'GPT-4, Cursor' },
  { id: 'w5', at: 2024.9, when: 'Nov', what: 'MCP' },
  { id: 'w6', at: 2025.15, when: 'Feb', what: 'Claude Code' },
  { id: 'w7', at: 2025.9, when: 'Nov', what: 'Claude Opus 4.5' },
]

const years = [2021, 2022, 2023, 2024, 2025, 2026].map(y => ({
  y,
  left: Math.max(0, x(Math.max(y, 2021.4))),
  right: Math.min(WIDTH, x(Math.min(y + 1, 2026.59))),
}))

const slots = reactive<Record<string, Slot>>({})
const labels = ref<Record<string, HTMLElement>>({})
const ready = ref(false)

// A label that covers another event's stem must sit above it, so stems never cross text.
function stack(events: Event[]) {
  const evs = [...events]
    .sort((a, b) => a.at - b.at)
    .map(e => ({ id: e.id, stem: x(e.at), w: labels.value[e.id]?.offsetWidth ?? 100, right: false, level: 1 }))
  const span = (a: typeof evs[number]) => a.right ? [a.stem - a.w, a.stem] : [a.stem, a.stem + a.w]

  for (let i = evs.length - 1; i >= 0; i--) {
    const a = evs[i]
    const overflows = a.stem + a.w > WIDTH
    const coversRightAligned = evs.slice(i + 1).some(b => b.right && b.stem < a.stem + a.w + MARGIN)
    a.right = overflows || coversRightAligned
  }

  for (let pass = 0; pass < 100; pass++) {
    let changed = false
    for (const a of evs) {
      const [l, r] = span(a)
      for (const b of evs) {
        if (a !== b && b.stem > l - MARGIN && b.stem < r + MARGIN && a.level <= b.level) {
          a.level = b.level + 1
          changed = true
        }
      }
    }
    for (let i = 0; i < evs.length; i++) {
      for (let j = i + 1; j < evs.length; j++) {
        const [l1, r1] = span(evs[i])
        const [l2, r2] = span(evs[j])
        if (evs[i].level === evs[j].level && l1 < r2 + PAD && l2 < r1 + PAD) {
          evs[j].level++
          changed = true
        }
      }
    }
    if (!changed)
      break
  }

  for (const a of evs)
    slots[a.id] = { level: a.level, right: a.right }
}

const root = ref<HTMLElement>()

onMounted(async () => {
  await document.fonts?.ready
  const observer = new ResizeObserver(() => {
    if (ready.value || !root.value?.offsetWidth)
      return
    stack(us)
    stack(world)
    ready.value = true
    observer.disconnect()
  })
  observer.observe(root.value!)
})

function place(e: Event, above: boolean) {
  const s = slots[e.id] ?? { level: 1, right: false }
  const offset = GAP + (s.level - 1) * STEP
  return {
    left: `${x(e.at)}px`,
    transform: s.right ? 'translateX(-100%)' : undefined,
    textAlign: s.right ? 'right' as const : 'left' as const,
    ...(above
      ? { bottom: `${HEIGHT - LINE}px`, paddingBottom: `${offset}px` }
      : { top: `${LINE}px`, paddingTop: `${offset}px` }),
  }
}
</script>

<template>
  <div ref="root" class="tl" :class="{ ready }" :style="{ height: `${HEIGHT}px` }">
    <div
      v-for="(b, i) in years"
      :key="b.y"
      class="tl-band"
      :class="{ odd: i % 2 }"
      :style="{ left: `${b.left}px`, width: `${b.right - b.left}px` }"
    >
      {{ b.y }}
    </div>

    <div class="tl-line" :style="{ top: `${LINE}px` }" />

    <template v-for="[side, events] in ([['us', us], ['world', world]] as const)" :key="side">
      <div
        v-for="e in events"
        :key="e.id"
        class="tl-ev"
        :class="[`tl-${side}`, { right: slots[e.id]?.right }]"
        :style="place(e, side === 'us')"
      >
        <div :ref="el => { if (el) labels[e.id] = el as HTMLElement }" class="tl-label">
          <span v-if="e.stage" class="tl-stage">{{ e.stage }}</span><span v-if="e.when" class="tl-when">{{ e.when }}</span><span class="tl-what">{{ e.what }}</span>
        </div>
      </div>
    </template>

    <div
      v-for="e in [...world, ...us]"
      :key="`d${e.id}`"
      class="tl-dot"
      :class="e.id.startsWith('u') ? 'tl-dot-us' : 'tl-dot-world'"
      :style="{ left: `${x(e.at)}px`, top: `${LINE}px` }"
    />
  </div>
</template>

<style scoped>
.tl {
  position: relative;
  width: 891px;
}

.tl-ev {
  visibility: hidden;
}

.tl.ready .tl-ev {
  visibility: visible;
}

.tl-band {
  position: absolute;
  top: 0;
  bottom: 0;
  display: flex;
  align-items: flex-end;
  justify-content: center;
  padding-bottom: 2px;
  font-size: 15px;
  font-weight: 700;
  color: var(--bh-slate);
}

.tl-band.odd {
  background: rgba(132, 193, 252, 0.05);
}

.tl-line {
  position: absolute;
  left: 0;
  right: 0;
  height: 3px;
  margin-top: -1.5px;
  background: var(--bh-blue);
  border-radius: 2px;
}

.tl-ev {
  position: absolute;
  border-left: 1px solid var(--stem);
}

.tl-ev.right {
  border-left: 0;
  border-right: 1px solid var(--stem);
}

.tl-us {
  --stem: rgba(255, 119, 23, 0.7);
}

.tl-world {
  --stem: rgba(132, 193, 252, 0.6);
}

.tl-label {
  display: inline-block;
  padding: 0 6px;
  white-space: nowrap;
}

.tl-label {
  line-height: 16px;
}

.tl-when {
  margin-right: 5px;
  font-size: 9.5px;
  font-weight: 600;
  letter-spacing: 0.06em;
  text-transform: uppercase;
  color: var(--bh-sky);
}

.tl-what {
  font-size: 12px;
  line-height: 1.25;
}

.tl-us .tl-what {
  color: #fff;
  font-weight: 600;
}

.tl-world .tl-what {
  color: var(--bh-mist);
}

.tl-stage {
  display: inline-block;
  width: 15px;
  height: 15px;
  margin-right: 4px;
  border-radius: 999px;
  background: var(--bh-orange);
  color: var(--bh-navy);
  font-size: 9.5px;
  font-weight: 700;
  line-height: 15px;
  text-align: center;
  vertical-align: 1px;
}

.tl-dot {
  position: absolute;
  width: 9px;
  height: 9px;
  margin: -4.5px 0 0 -4.5px;
  border-radius: 999px;
  box-shadow: 0 0 0 2px var(--bh-navy);
}

.tl-dot-us {
  background: var(--bh-orange);
}

.tl-dot-world {
  background: var(--bh-sky);
}
</style>
