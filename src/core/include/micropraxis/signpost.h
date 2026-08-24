// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#pragma once
// Toggle this ON/OFF at compile time
#ifndef ENABLE_SIGNPOSTS
#define ENABLE_SIGNPOSTS 1
#endif
#if ENABLE_SIGNPOSTS && defined(__APPLE__)
#include <os/log.h>
#include <os/signpost.h>
namespace sp {
inline os_log_t &log() {
  static os_log_t instance =
      os_log_create("RYAN", OS_LOG_CATEGORY_POINTS_OF_INTEREST);
  return instance;
}
// RAII scoped interval
class Scoped {
public:
  Scoped(const char *name) : name_(name), id_(os_signpost_id_generate(log())) {
    os_signpost_interval_begin(log(), id_, "interval", "%{public}s", name_);
  }
  ~Scoped() {
    os_signpost_interval_end(log(), id_, "interval", "%{public}s", name_);
  }

private:
  const char *name_;
  os_signpost_id_t id_;
};
// Instant event
inline void event(const char *name) {
  os_signpost_id_t id = os_signpost_id_generate(log());
  os_signpost_event_emit(log(), id, "event", "%{public}s", name);
}
} // namespace sp
// Macros for ergonomic use
#define SIGNPOST_SCOPE(name) sp::Scoped __sp_##__LINE__(name)
#define SIGNPOST_EVENT(name) sp::event(name)
#else
// No-op fallback (non-macOS or disabled)
namespace sp {
class Scoped {
public:
  Scoped(const char *) {}
};
inline void event(const char *) {}
} // namespace sp
// Macros become no-ops
#define SIGNPOST_SCOPE(name)
#define SIGNPOST_EVENT(name)
#endif
