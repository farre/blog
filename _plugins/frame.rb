module Jekyll
  class FrameBlock < Liquid::Block
    def render(context)
      site = context.registers[:site]
      converter = site.find_converter_instance(Jekyll::Converters::Markdown)
      "\n<div class=\"frame\">\n#{converter.convert(super)}</div>\n"
    end
  end
end

Liquid::Template.register_tag('frame', Jekyll::FrameBlock)
