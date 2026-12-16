# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("check_compiler_optimization", {
  describe("when the C++ code was compiled with optimizations", {
    it("is silent", {
      local_mocked_bindings(glue_compiled_with_optimization = function() TRUE)

      expect_no_message(check_compiler_optimization())
    })
  })

  describe("when the C++ code was compiled without optimizations", {
    it("signals a micropraxis_message", {
      local_mocked_bindings(
        glue_compiled_with_optimization = function() FALSE
      )

      expect_message(
        check_compiler_optimization(),
        class = "micropraxis_message"
      )
    })

    it("can be silenced with suppressPackageStartupMessages()", {
      local_mocked_bindings(
        glue_compiled_with_optimization = function() FALSE
      )

      expect_no_message(
        suppressPackageStartupMessages(check_compiler_optimization())
      )
    })
  })
})
