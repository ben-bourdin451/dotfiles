<script setup lang="ts">
import onDark from '../assets/wordmark-light.png'
import onLight from '../assets/wordmark-dark.png'
</script>

<template>
  <img :src="onDark" class="bh-footer bh-footer-light" alt="Small Business AI Builder Tour">
  <img :src="onLight" class="bh-footer bh-footer-dark" alt="Small Business AI Builder Tour">
</template>
