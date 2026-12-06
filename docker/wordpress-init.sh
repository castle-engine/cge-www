#!/bin/bash
set -euo pipefail

# ----------------------------------------------------------------------------
# Initialize WordPress database for local testing, if not initialized yet:
# install WordPress, activate CGE theme and plugins (like on production),
# add some sample posts.
#
# Run automatically at container start, by start.sh.
# Does nothing if WordPress is already installed in the database,
# so it will not touch your data (e.g. imported from a real backup).
# ----------------------------------------------------------------------------

WP_ADMIN_PASSWORD='wppassword'

# Note: WP-CLI is configured by wp-cli.yml.

if wp core is-installed; then
  echo 'WordPress database already initialized, nothing to do.'
  exit 0
fi

echo 'Initializing WordPress database.'

wp core install \
  --title='Castle Game Engine (local testing)' \
  --admin_user=admin \
  --admin_password="$WP_ADMIN_PASSWORD" \
  --admin_email=admin@example.com \
  --skip-email

wp theme activate cge

# Plugins used to write posts, like on production:
# - Classic Editor
# - Jetpack, for Markdown (works in Jetpack "offline mode", without connecting to WordPress.com)
# - Urvanov Syntax Highlighter
wp plugin activate classic-editor jetpack urvanov-syntax-highlighter
wp jetpack module activate markdown
wp option update wpcom_publish_posts_with_markdown 1

# Configure syntax highlighter like on production.
# - fallback-lang: highlight code blocks as Pascal by default.
# - theme, font, font-size-enable: Monokai theme, monospace font, don't force font size.
# - decode: decode HTML entities in code. Needed since Jetpack Markdown
#   stores code with HTML entities (like "&lt;"), without this they would be
#   escaped again and shown literally.
# - backquote, inline-tag, inline-wrap: don't capture/highlight inline code.
# - toolbar: 2 = never show the toolbar.
# (load_settings creates the options, with defaults, if they don't exist yet.)
wp eval 'Urvanov_Syntax_Highlighter_Settings_WP::load_settings(true);
  $options = Urvanov_Syntax_Highlighter_Settings_WP::get_settings();
  $options["fallback-lang"] = "delphi";
  $options["theme"] = "monokai";
  $options["font"] = "monospace";
  $options["font-size-enable"] = false;
  $options["decode"] = true;
  $options["backquote"] = false;
  $options["inline-tag"] = false;
  $options["inline-wrap"] = false;
  $options["toolbar"] = 2;
  Urvanov_Syntax_Highlighter_Settings_WP::save_settings($options);'

# Remove default "Hello world!" post, add our sample posts instead.
wp post delete 1 --force

# Sample posts, from /usr/local/share/cge-sample-posts/*.md
# (docker/sample-posts/ in cge-www repository).
# Each post has 2 images from htdocs/images/original_size/,
# imported to WordPress media, used in [gallery] (like our real posts),
# the 1st image is also a featured image.
POST_IMAGES=(
  [1]="editor_dark_mode.png dragon_0.png"
  [2]="editor_platforms.png android_emulator_2.png"
  [3]="caffeine_x3d.png convert-to-x3d.png"
  [4]="fog_4_with_background.png occlusion_culling.png"
  [5]="castle-model-viewer-mobile-3.jpg bump_demo_leaf.png"
)

for I in 1 2 3 4 5; do
  read -r IMAGE_1 IMAGE_2 <<< "${POST_IMAGES[$I]}"
  IMAGE_ID_1=$(wp media import "/var/www/html/images/original_size/$IMAGE_1" --porcelain)
  IMAGE_ID_2=$(wp media import "/var/www/html/images/original_size/$IMAGE_2" --porcelain)

  POST_ID=$( {
      echo "[gallery type=\"rectangular\" link=\"file\" columns=\"1\" ids=\"$IMAGE_ID_1,$IMAGE_ID_2\"]"
      echo
      cat "/usr/local/share/cge-sample-posts/$I.md"
    } | wp post create - \
      --post_status=publish \
      --post_date="2026-01-0$I 12:00:00" \
      --post_title="Sample news $I" \
      --porcelain)
  wp post meta set "$POST_ID" _thumbnail_id "$IMAGE_ID_1" > /dev/null
  echo "Created post $POST_ID: \"Sample news $I\", images $IMAGE_1, $IMAGE_2"
done

echo "WordPress initialized. Log in to http://localhost:8777/wp/wp-admin/ as \"admin\" with password \"$WP_ADMIN_PASSWORD\"."
