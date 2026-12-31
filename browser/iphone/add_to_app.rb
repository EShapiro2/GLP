# add_to_app.rb <Runner.xcodeproj> <app id> <build number>: adds the Browser to the
# project of a Sphere App, for one build: a target of the type ExtensionKit extension,
# embedded in the App, and the App's half of the link, compiled into the App with the
# condition BROWSER (glp_multiagent/ios/Runner/AppDelegate.swift).  The caller puts the
# project back (phones/tools/build-sphere.sh).
require 'fileutils'
require 'xcodeproj'

path, app_id, number = ARGV
abort 'usage: add_to_app.rb <Runner.xcodeproj> <app id> <build number>' unless number
here = File.expand_path(__dir__)
project = Xcodeproj::Project.open(path)
app = project.targets.find { |t| t.name == 'Runner' } or abort 'no target Runner'
abort 'the Browser is there already' if project.targets.any? { |t| t.name == 'BrowserPage' }

# The compiler takes the App's id only as a literal.
made = File.join(here, 'out', 'Page')
FileUtils.mkdir_p(made)
text = File.read(File.join(here, 'Page', 'BrowserExtension.swift'))
named = text.sub('host: "com.eshapiro.browserhost"', %(host: "#{app_id}"))
abort 'BrowserExtension.swift does not name its App' if named == text
File.write(File.join(made, 'BrowserExtension.swift'), named)

group = project.main_group.new_group('Browser')
files = lambda { |d| Dir[File.join(here, d, '*.swift')].sort.map { |f| group.new_file(f) } }
link = files.call('Link')
app.add_file_references(link + files.call('AppSide') + files.call('AppSideFlutter'))
app.build_configurations.each do |c|
  s = c.build_settings
  s['EX_ENABLE_EXTENSION_POINT_GENERATION'] = 'YES'
  s['SWIFT_ACTIVE_COMPILATION_CONDITIONS'] = [s['SWIFT_ACTIVE_COMPILATION_CONDITIONS'] || '$(inherited)', 'BROWSER'].flatten.join(' ')
end

page = project.new_target(:app_extension, 'BrowserPage', :ios, '26.0')
page.product_type = 'com.apple.product-type.extensionkit-extension'
page.frameworks_build_phase.clear
page.product_reference.explicit_file_type = 'wrapper.extensionkit-extension'
own = Dir[File.join(here, 'Page', '*.swift')].sort.reject { |f| File.basename(f) == 'BrowserExtension.swift' }
page.add_file_references((own + [File.join(made, 'BrowserExtension.swift')]).map { |f| group.new_file(f) } + link)
team = app.build_configurations.first.build_settings['DEVELOPMENT_TEAM']
page.build_configurations.each do |c|
  s = c.build_settings
  s.update(
    'BROWSER_APP_ID' => app_id,
    'PRODUCT_BUNDLE_IDENTIFIER' => "#{app_id}.browser",
    'PRODUCT_NAME' => '$(TARGET_NAME)',
    'INFOPLIST_FILE' => File.join(here, 'Page', 'Info.plist'),
    'INFOPLIST_KEY_CFBundleDisplayName' => 'Browser',
    'GENERATE_INFOPLIST_FILE' => 'YES',
    'EX_ENABLE_EXTENSION_POINT_GENERATION' => 'YES',
    'MARKETING_VERSION' => '1.0',
    'CURRENT_PROJECT_VERSION' => number,
    'SWIFT_VERSION' => '5.0',
    'IPHONEOS_DEPLOYMENT_TARGET' => '26.0',
    'TARGETED_DEVICE_FAMILY' => '1,2',
    'CODE_SIGN_STYLE' => 'Automatic',
    'SKIP_INSTALL' => 'YES',
    'LD_RUNPATH_SEARCH_PATHS' => ['$(inherited)', '@executable_path/Frameworks', '@executable_path/../../Frameworks']
  )
  s['DEVELOPMENT_TEAM'] = team if team
  c.base_configuration_reference = nil
end

app.add_dependency(page)
embed = project.new(Xcodeproj::Project::Object::PBXCopyFilesBuildPhase)
embed.name = 'Embed the Browser'
embed.symbol_dst_subfolder_spec = :products_directory
embed.dst_path = '$(EXTENSIONS_FOLDER_PATH)'
file = embed.add_file_reference(page.product_reference)
file.settings = { 'ATTRIBUTES' => ['RemoveHeadersOnCopy'] }
# Before Flutter's own script, which reads the whole App: after it, Xcode finds a circle.
at = app.build_phases.index { |p| p.display_name == 'Thin Binary' } || app.build_phases.length
app.build_phases.insert(at, embed)
project.save
