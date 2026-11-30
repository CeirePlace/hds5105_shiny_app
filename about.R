
# ABOUT ------------------------------------------------------------------------
about_view <- tabPanelBody("about_view",
                           # ADD about section
                           box(title = "About the Digitalis Investigation Group Dataset", 
                               status = "primary", 
                               solidHeader = TRUE,
                               collapsible = TRUE, 
                               width = 12,
                               includeMarkdown("about.Rmd"))
)