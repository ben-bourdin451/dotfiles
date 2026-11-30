<script setup lang="ts">
import presentedBy from '../assets/presented-by-bluehost.png'

defineProps<{ city: string }>()
</script>

<template>
  <svg
    class="bh-lockup"
    viewBox="0 0 2045 806"
    role="img"
    :aria-label="`Small Business AI Builder Tour, ${city}. Learn. Leverage. Launch. Presented by Bluehost`"
  >
    <rect x="1" y="0" width="476" height="454" rx="76" fill="var(--bh-brand)" />
    <rect x="154" y="474" width="170" height="151" rx="25" fill="var(--bh-brand-soft)" />
    <g style="font-family: Poppins; fill: #fff">
      <text x="537" y="93.2" style="font-size: 87px; font-weight: 400; letter-spacing: -0.034em">Small Business</text>
      <text x="537" y="305.4" style="font-size: 201.5px; font-weight: 700; letter-spacing: -0.032em">AI Builder Tour</text>
      <text x="537" y="484" style="font-size: 127.3px; font-weight: 700; letter-spacing: -0.029em; fill: var(--bh-brand)">{{ city }}</text>
      <text x="537" y="643.6" style="font-size: 87.3px; font-weight: 300; font-style: italic">Learn. Leverage. Launch.</text>
    </g>
    <image :href="presentedBy" x="541" y="733" width="669" height="67" />
  </svg>
</template>
