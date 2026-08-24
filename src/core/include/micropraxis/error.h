// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#pragma once
#include <stdexcept>
#include <string>

namespace micropraxis {

// The base error class: catch this to catch anything from micropraxis. You can
// add more specific errors if you need to.
class Error : public std::runtime_error {
public:
  explicit Error(const std::string &msg) : std::runtime_error(msg) {}
};

} // namespace micropraxis
