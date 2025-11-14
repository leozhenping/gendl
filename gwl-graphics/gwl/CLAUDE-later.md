#### Menu System Development

**Immediate Priority**: Transform the current simple "Test Menu" into a functional MacOS-style dropdown menu system

##### 1. Dropdown Menu Structure
- Replace current simple div with proper dropdown HTML structure
- Add CSS for hover-triggered visibility (using group-hover in Tailwind)
- Reference `/projects/gendl/apps/geysr/source/menu.gdl` and `menu-node.gdl` for MacOS-style architecture

##### 2. View Menu Implementation
**Graphics Format Section:**
- Replace explicit `menu-form-control` in test page with menu-driven format switching
- Options: "Wireframe (SVG)" and "Shaded (X3DOM)"
- Show current selection with checkmark (✓)
- Implement server callbacks to update `(the image-format)` slot

**Perspective Section:**
- Add perspective/viewpoint options: Trimetric, Top, Front, Left, Right, Bottom
- Connect to `(the projection-key)` and `(the projection-vector)` slots
- Reference `*standard-views*` hash table for projection vectors

##### 3. Server Integration
- Implement gdl-ajax-call handlers for menu selections
- Update viewport state server-side (image-format, projection-key)
- Ensure smooth transitions between formats and viewpoints
- Maintain pan/zoom state during format/perspective changes

##### 4. Menu Modularity
- Extract menu logic into reusable computed-slots or functions
- Allow easy addition of new menu items and sections
- Consider menu configuration via input-slots for customization

##### 5. Advanced Features (Future)
- File menu (Export, Save View, etc.)
- Tools menu (Measurements, Annotations)
- Help menu (Shortcuts, About)
- Context-sensitive menu items based on viewport state
