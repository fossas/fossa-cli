require "bundler-source-mpath"

# The source plugin from Bundler's spec/plugins/source/example_spec.rb.
class MPath < Bundler::Plugin::API
  source "mpath"

  attr_reader :path

  def initialize(opts)
    super

    @path = Pathname.new options["uri"]
  end

  def fetch_gemspec_files
    @spec_files ||= begin
      glob = "{,*,*/*}.gemspec"
      search_path = installed? ? install_path : path
      Dir["#{search_path}/#{glob}"]
    end
  end

  def install(spec, opts)
    mkdir_p(install_path.parent)
    require "fileutils"
    FileUtils.cp_r(path, install_path)

    spec_path = install_path.join("#{spec.full_name}.gemspec")
    spec_path.open("wb") {|f| f.write spec.to_ruby }
    spec.loaded_from = spec_path.to_s

    post_install(spec)

    nil
  end
end
