FROM mcr.microsoft.com/dotnet/sdk:10.0
RUN apt-get update \
 && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
      pulseaudio pulseaudio-utils libpulse0 \
      pipewire pipewire-pulse wireplumber libspa-0.2-modules \
      libasound2t64 alsa-utils \
 && rm -rf /var/lib/apt/lists/*
