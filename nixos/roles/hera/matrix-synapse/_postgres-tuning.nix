# From http://pgconfigurator.cybertec.at/, adjusted 2026-09-09 for 8 vCPUs / 23 GB shared with Synapse.
{
  # Connectivity;
  max_connections = 100; # Synapse leaves cp_min/cp_max unset, so Twisted's adbapi defaults (3/5) apply; five Synapse processes need 25.
  superuser_reserved_connections = 3;
  # Memory Settings;
  shared_buffers = "4 GB";
  work_mem = "32 MB";
  maintenance_work_mem = "1 GB";
  huge_pages = "off";
  effective_cache_size = "12 GB";
  effective_io_concurrency = 100; # concurrent IO only really activated if OS supports posix_fadvise function;
  random_page_cost = 1.25; # speed of random disk access relative to sequential access (1.0);
  # Monitoring;
  shared_preload_libraries = "pg_stat_statements"; # per statement resource usage stats;
  track_io_timing = "on"; # measure exact block IO times;
  track_functions = "pl"; # track execution times of pl-language procedures if any;
  # Replication;
  wal_level = "replica"; # consider using at least "replica";
  max_wal_senders = 0;
  synchronous_commit = "on";

  # Checkpointing: ;
  checkpoint_timeout = "15 min";
  checkpoint_completion_target = 0.9;
  max_wal_size = "4 GB";
  min_wal_size = "1 GB";

  # WAL writing;
  wal_compression = "on";
  wal_buffers = -1; # auto-tuned by Postgres till maximum of segment size (16MB by default);
  wal_writer_delay = "200ms";
  wal_writer_flush_after = "1MB";

  # Background writer;
  bgwriter_delay = "200ms";
  bgwriter_lru_maxpages = 100;
  bgwriter_lru_multiplier = 2.0;
  bgwriter_flush_after = 0;

  # Parallel queries: ;
  max_worker_processes = 8;
  max_parallel_workers_per_gather = 4;
  max_parallel_maintenance_workers = 4;
  max_parallel_workers = 8;
  parallel_leader_participation = "on";

  # Autovacuum: state_groups_state has 1e8 rows, the 20 % default lets 2e7 dead rows pile up.
  autovacuum_vacuum_scale_factor = 0.05;
  autovacuum_analyze_scale_factor = 0.02;
  autovacuum_vacuum_cost_limit = 1000;

  # Advanced features ;
  enable_partitionwise_join = "on";
  enable_partitionwise_aggregate = "on";
  jit = "on";
}
