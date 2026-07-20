{ pkgs, ... }:
{
  boot.kernelParams = [
    # Lift the amdgpu GTT ceiling to 48 GiB (48 GiB / 4 KiB pages) so the model plus
    # a large KV cache fit on the iGPU instead of spilling to CPU.
    "ttm.pages_limit=12582912"
    # Disable CWSR: on gfx1103 the queue-eviction/preempt path wedges the MES under
    # sustained compute (REMOVE_QUEUE fails), triggering GPU resets that take the
    # display down with it. Turning off wave save/restore avoids that path.
    "amdgpu.cwsr_enable=0"
  ];

  services.ollama = {
    enable = true;
    package = pkgs.ollama-rocm;
    # 780M is gfx1103 (no upstream ROCm libs); override to the compatible gfx1100.
    rocmOverrideGfx = "11.0.0";
    # ollama drops integrated GPUs by default; opt the 780M back in.
    environmentVariables.OLLAMA_IGPU_ENABLE = "1";
    # gemma4:26b for quality (MoE, 3.8B active), qwen3:1.7b as a fast one for easy
    # tasks; both stay resident in the 48 GiB GTT.
    loadModels = [
      "gemma4:26b"
      "qwen3:1.7b"
    ];
  };

  # On cold boot ollama probes for GPUs before amdgpu finishes and silently falls
  # back to CPU. Wait for the KFD topology to show a GPU node (gpu_id != 0) first.
  systemd.services.ollama.serviceConfig.ExecStartPre = pkgs.writeShellScript "wait-for-kfd-gpu" ''
    for _ in $(seq 1 60); do
      for gpu_id in /sys/class/kfd/kfd/topology/nodes/*/gpu_id; do
        [ -r "$gpu_id" ] && [ "$(cat "$gpu_id")" != 0 ] && exit 0
      done
      sleep 0.5
    done
    echo "wait-for-kfd-gpu: no GPU topology node after 30s, starting on CPU" >&2
  '';

  environment.persistence.unsnapshoted.directories = [ "/var/lib/private/ollama" ];
}
