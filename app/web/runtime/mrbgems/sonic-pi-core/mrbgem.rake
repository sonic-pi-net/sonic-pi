MRuby::Gem::Specification.new("sonic-pi-core") do |spec|
  spec.license = "MIT"
  spec.author = "Sam Aaron"
  spec.summary = "What the Sonic Pi runtime needs from C: exact float printing, Ruby's Float#round, where a syntax error is, where each list is written, the lines of each statement"
  spec.add_dependency "mruby-compiler"

  # written_sites (src/core.c) walks the tree of the compiler's own parser, Prism: its headers, as the compiler
  # gem sees them (the generated ones are in the build's own directory)
  compiler = "#{MRUBY_ROOT}/mrbgems/mruby-compiler"
  cc.include_paths << "#{compiler}/include" << "#{build.build_root}/prism/include" << "#{compiler}/vendor/prism/include"
  cc.defines << "MRC_TARGET_MRUBY" unless cc.defines.flatten.include?("MRC_TARGET_MRUBY")
end
