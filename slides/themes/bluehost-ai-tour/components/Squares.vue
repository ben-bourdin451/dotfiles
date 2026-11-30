<script setup lang="ts">
import { computed } from 'vue'

type Rect = [x: number, y: number, w: number, h: number]

const props = withDefaults(defineProps<{
  variant?: 'cover' | 'title' | 'end' | 'corner'
}>(), { variant: 'title' })

const SETS: Record<string, Rect[]> = {
  cover: [
    [899, 176.5, 151.4, 144.6], [948.2, 329, 55.4, 50.7],
    [837.1, 423.7, 151.4, 144.6], [886.3, 576.2, 55.4, 50.7],
    [803.6, 270.5, 55.4, 50.7],
    [755.6, -34.6, 151.4, 144.6], [804.7, 117.9, 55.4, 50.7],
    [930.5, -4.9, 55.4, 50.7],
    [-80.2, 60.6, 147.7, 141], [-34.5, 209.4, 54.1, 49.5],
    [-38.4, 296.2, 147.7, 141], [7.3, 444.9, 54.1, 49.5],
    [102, 107.1, 54.1, 49.5],
  ],
  title: [
    [834.5, 170.4, 160.5, 153.2], [886.6, 332, 58.8, 53.7],
    [768.9, 432.3, 160.5, 153.2], [821, 593.9, 58.8, 53.7],
    [733.3, 270, 58.8, 53.7],
    [682.5, -53.3, 160.5, 153.2], [734.6, 108.3, 58.8, 53.7],
    [867.9, -21.8, 58.8, 53.7],
  ],
  end: [
    [886.1, 71.8, 147.7, 141], [931.8, 220.5, 54.1, 49.5],
    [704.2, -66.6, 147.7, 141], [749.9, 82.2, 54.1, 49.5],
    [650.1, 137.3, 54.1, 49.5],
  ],
  corner: [
    [850.1, 253.2, 147.7, 141], [895.8, 401.9, 54.1, 49.5],
  ],
}

const rects = computed(() => SETS[props.variant].map(([x, y, w, h]) => ({
  x, y, width: w, height: h, rx: Math.min(w, h) / 6,
})))
</script>

<template>
  <svg class="bh-squares" viewBox="0 0 960 540" preserveAspectRatio="none" aria-hidden="true">
    <rect v-for="(r, i) in rects" :key="i" v-bind="r" />
  </svg>
</template>
