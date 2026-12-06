<?php /* -*- mode: kambi-php -*- */
/* Following https://codex.wordpress.org/Child_Themes */

/* Include main CGE PHP functions (and variables and constants...). */

global $castle_wordpress;
$castle_wordpress = true;

// let Wordpress wp-syntax plugin to define Geshi class
global $castle_disable_cge_geshi;
$castle_disable_cge_geshi = true;

/* Note: using ABSPATH to include.

   Using relative paths is not reliable. We used to have this hack:

   It would be more intuitive to set

     $castle_php_path = '../../../../';

   but the functions.php is included in a special way it seems
   (probably using eval and not require), so the current directory right now
   is exactly in the Wordpress root (it is not inside wp-content/themes/cge/).
   So we only need to go 1 level higher, from Wordpress root to CGE website root.

      global $castle_php_path;
      if (is_admin()) {
          $castle_php_path = '../../';
      } else {
          $castle_php_path = '../';
      }

    ... but this fails for https://castle-engine.io/wp/wp-admin/network/admin.php
*/
global $castle_php_path;
$castle_php_path = ABSPATH . '../';
require_once($castle_php_path . 'castle_engine_functions.php');

/* Do not call deprecated (since WordPress 6.4) the_block_template_skip_link
   at wp_footer.

   WordPress unhooks it itself in wp_enqueue_block_template_skip_link,
   called by wp_head. But our main page (index-wp-news.php) loads WordPress
   after the page header was already printed, so wp_head is never called there,
   and wp_footer would call the deprecated function, causing a deprecation warning.

   Note: This is possibly not necessary anymore,
   because using this does *not* cause wp_footer() call anymore,
   because we reset $castle_wordpress to false afterwards.

   The skip link is only for block themes, so it would do nothing for our theme
   anyway.

   See WordPress sources:
   - https://github.com/WordPress/WordPress/blob/7.1.5/wp-includes/default-filters.php#L779-L780
   - https://github.com/WordPress/WordPress/blob/7.1.5/wp-includes/theme-templates.php#L110-L122
   - https://github.com/WordPress/WordPress/blob/7.1.5/wp-includes/deprecated.php#L6143-L6151
*/
remove_action('wp_footer', 'the_block_template_skip_link');

add_action('wp_enqueue_scripts', 'cge_theme_enqueue_styles');
function cge_theme_enqueue_styles()
{
    //wp_enqueue_style('parent-style', get_template_directory_uri() . '/style.css');
    wp_enqueue_style('child-style',
        get_stylesheet_directory_uri() . '/style.css',
        //array('parent-style'),
        array(),
        wp_get_theme()->get('Version')
    );
}

/**
 * Gets a nicely formatted string for the published date.
 *
 * Customize the twentyseventeen_time_link function,
 * to not show the get_the_modified_date
 * (which is always different than the published date for CGE old news,
 * and we don't want to show it).
 */
function twentyseventeen_time_link()
{
    $time_string = '<time class="entry-date published updated" datetime="%1$s">%2$s</time>';

    $time_string = sprintf( $time_string,
        get_the_date( DATE_W3C ),
        get_the_date()
    );

    // Wrap the time string in a link, and preface it with 'Posted on'.
    return sprintf(
        /* translators: %s: post date */
        __( '<span class="screen-reader-text">Posted on</span> %s', 'twentyseventeen' ),
        '<a href="' . esc_url( get_permalink() ) . '" rel="bookmark">' . $time_string . '</a>'
    );
}

/**
 * CGE customized gallery shortcode, that uses castle_thumbs in turn.
 *
 * See https://codex.wordpress.org/Plugin_API/Filter_Reference/post_gallery
 */
function cge_gallery_shortcode($output, $attr, $instance)
{
    $post = get_post();

    $html5 = current_theme_supports( 'html5', 'gallery' );
    $atts = shortcode_atts( array(
        'order'      => 'ASC',
        'orderby'    => 'menu_order ID',
        'id'         => $post ? $post->ID : 0,
        'itemtag'    => $html5 ? 'figure'     : 'dl',
        'icontag'    => $html5 ? 'div'        : 'dt',
        'captiontag' => $html5 ? 'figcaption' : 'dd',
        'columns'    => 3,
        'size'       => 'thumbnail',
        'include'    => '',
        'exclude'    => '',
        'link'       => ''
    ), $attr, 'gallery' );

    $id = intval( $atts['id'] );

    if ( ! empty( $atts['include'] ) ) {
        $_attachments = get_posts( array( 'include' => $atts['include'], 'post_status' => 'inherit', 'post_type' => 'attachment', 'post_mime_type' => 'image', 'order' => $atts['order'], 'orderby' => $atts['orderby'] ) );

        $attachments = array();
        foreach ( $_attachments as $key => $val ) {
            $attachments[$val->ID] = $_attachments[$key];
        }
    } elseif ( ! empty( $atts['exclude'] ) ) {
        $attachments = get_children( array( 'post_parent' => $id, 'exclude' => $atts['exclude'], 'post_status' => 'inherit', 'post_type' => 'attachment', 'post_mime_type' => 'image', 'order' => $atts['order'], 'orderby' => $atts['orderby'] ) );
    } else {
        $attachments = get_children( array( 'post_parent' => $id, 'post_status' => 'inherit', 'post_type' => 'attachment', 'post_mime_type' => 'image', 'order' => $atts['order'], 'orderby' => $atts['orderby'] ) );
    }

    if ( empty( $attachments ) ) {
        return '';
    }

    if ( is_feed() ) {
        $output = "\n";
        foreach ( $attachments as $att_id => $attachment ) {
            $output .= wp_get_attachment_link( $att_id, $atts['size'], true ) . "\n";
        }
        return $output;
    }

    $columns = intval( $atts['columns'] );

    $images = array();
    foreach ($attachments as $id => $attachment) {
        $thumb_img = wp_get_attachment_image_src($id, 'thumbnail');
        $images[] = array(
            'url_full' => esc_url(wp_get_attachment_url($id)),
            'url_thumb' => esc_url($thumb_img[0] /* wp_get_attachment_thumb_url($id) */),
            // Note:
            //   wp_get_attachment_image_sizes($id, 'thumbnail')
            // does not contain intrinsic image sizes.
            'sizes_thumb' => ' width="' . absint($thumb_img[1]) . '" height="' . absint($thumb_img[2]) . '" ',
            'titlealt' => esc_attr($attachment->post_title),
        );
    }
    return castle_thumbs($images, $columns);
}
add_filter( 'post_gallery', 'cge_gallery_shortcode', 10, 3 );

/**
 * Get CGE main URL, to be used in links like <a href="[cge]xxx.php">
 *
 * Allows to write links that reference main CGE pages
 * (that may be at various levels above current page,
 * since Wordpress URLs may look like /xxx or /2017/xx/xx/...).
 * And allows to write links that works on this Wordpress install,
 * good for testing on localhost or on cge-www-preview.
 *
 * So simple, inspired by
 * http://wpsnacks.com/wordpress-code-snippets/how-to-create-a-shortcode-to-display-the-wordpress-site-url/
 *
 * OBSOLETE.
 * You can just write https://castle-engine.io/ explicitly. Using this shortcode
 * was tiresome, and without much gain. cge-www-preview isn't maintained any longer.
 */
function cge_shortcode()
{
  return CURRENT_URL;
}
add_shortcode('cge','cge_shortcode');

/* Base API reference URL, like https://castle-engine.io/apidoc/html/ on production.
 *
 * OBSOLETE.
 * Use cgeRef to link to API reference, it is easier and shorter.
 */
function cgeapi_shortcode()
{
  global $castle_apidoc_url;
  return $castle_apidoc_url;
}
add_shortcode('cgeapi','cgeapi_shortcode');

/* Make HTML link to API reference.
 * See cge-www/README.md for docs fof cgeref,
 * we use this in AsciiDoctor, PHP and Wordpress shortcode consistently.
 */
function cgeref_shortcode($atts)
{
  return cgeRef($atts['id'], @$atts['title']);
}
add_shortcode('cgeref','cgeref_shortcode');

/* Make HTML images block.
 * See cge-www/README.md for docs fof cgeimg,
 * we use this in AsciiDoctor, PHP and Wordpress shortcode consistently.
 */
function cgeimg_shortcode($atts)
{
  if (in_array('block', $atts)) {
    $placement = 'block';
  } else
  if (in_array('float', $atts)) {
    $placement = 'float';
  } else {
    throw new ErrorException('Invalid cgeimg placement: ' . $placement);
  }

  $images_strings = explode(',', $atts['images']);
  $images = array();
  foreach ($images_strings as $image_str) {
    $image_str_split = explode('|', $image_str);
    if (count($image_str_split) != 2) {
      throw new ErrorException('Expected 2 items in image string split by |: ' . $image_str);
    }
    $images[] = array(
      'filename' => trim($image_str_split[0]),
      'titlealt' => trim($image_str_split[1]),
    );
  }

  return cgeImg($placement, $images);
}
add_shortcode('cgeimg','cgeimg_shortcode');

/**
 * Replaces 'Continue reading' link from Twenty Seventeen with our own,
 * ending with special arrow character.
 *
 * Test it on:
 * - search: http://localhost:8777/wp/?s=release
 * - RSS feed: http://localhost:8777/wp/feed/
 */
function cge_excerpt_more( $link ) {
    if ( is_admin() ) {
        return $link;
    }

    /* translators: %s: Name of current post */
    if (is_feed()) {
        $ending = 'Continue reading  ' . cge_continue_suffix();
        /* Do not add <span class="screen-reader-text"> with title in RSS,
           it would be visible (in HTML, it's hidden by CSS */
    } else {
        $ending = sprintf( __( 'Continue reading  ' . cge_continue_suffix() . '<span class="screen-reader-text"> "%s"</span>', 'twentyseventeen' ), get_the_title( get_the_ID() ));
    }

    $link = sprintf( '<p class="link-more"><a href="%1$s" class="more-link">%2$s</a></p>',
        esc_url( get_permalink( get_the_ID() ) ),
        $ending
    );
    return ' &hellip; ' . $link;
}
add_filter( 'excerpt_more', 'cge_excerpt_more', 100 );

function cge_continue_suffix()
{
    return '➤';
    // https://unicode-table.com/en/sets/arrows-symbols/
    // http://xahlee.info/comp/unicode_arrows.html
    //'→';
}

/* Add an image size.
   See https://developer.wordpress.org/reference/functions/add_image_size/
   Force size 600x300 (regardless of original aspect ratio),
   if necessary the image will be cropped using the top part.
   Hint: force regeneration by
   https://wordpress.org/plugins/regenerate-thumbnails/

   Note: 600x300 is safer, as on mobile news images are quite wide
   on main page. But on desktop, 300x150 is already more than necessary. */
add_image_size('news-teaser', 300, 150, array('center', 'top'));

// Always send mail from wordpress@castle-engine.io
// See https://www.wpbeginner.com/plugins/how-to-change-sender-name-in-outgoing-wordpress-email/
function cge_sender_email($original_email_address)
{
  return 'wordpress@castle-engine.io';
}
add_filter('wp_mail_from', 'cge_sender_email');

// Customize post published on Discourse.
//
// See https://meta.discourse.org/t/wp-discourse-template-customization/50754
// https://meta.discourse.org/t/wp-discourse-plugin-installation-and-setup/50752
// Original content: https://github.com/discourse/wp-discourse/blob/beta/templates/html-templates.php
function cge_publish_format($input)
{
    ob_start();
    ?>

{excerpt}

    <?php
// <div class="cge-wordpress-news">
// ... this has no effect, CSS classes are stripped when rendering Markdown by Discourse.

//----
//News originally published on: {blogurl} . You're welcome to comment on it below!

    $output = ob_get_clean();

    return $output;
}
add_filter('discourse_publish_format_html', 'cge_publish_format');

/* Note: hook automatic_updates_is_vcs_checkout is declared with 2 params, but sometimes only 1 is passed?
   Declaration below makes https://castle-engine.io/wp/wp-admin/update-core.php fail.
   See https://developer.wordpress.org/reference/hooks/automatic_updates_is_vcs_checkout/
// function cge_automatic_updates_is_vcs_checkout(bool $checkout, string $context)
*/

function cge_automatic_updates_is_vcs_checkout()
{
  // Our Wordpress is indeed under VCS, but we know what we're doing, and we *want* simple automatic Wordpress updates
  return false;
}
add_filter('automatic_updates_is_vcs_checkout', 'cge_automatic_updates_is_vcs_checkout');

/* Michalis fix:
It seems that combination of Jetpack Markdown processing +
https://wordpress.org/plugins/urvanov-syntax-highlighter/
is not perfect. At the end, we get newline + </code>, which is stripped by
this plugin (urvanov-...) but additional newline remains.
This additional newline is clearly visible in the output, esp. as the
plugin adds line numbers, so e.g. I want to show 2-line code

```delphi
Controllers.Initialize;
MyWalkNavigation.UseGameController;
```

on https://castle-engine.io/wp/2025/06/08/game-controllers-gamepads-joysticks-new-comfortable-api-and-example-of-walking-and-talking-using-gamepad-from-delphi-summit-2025/

... but without this fix, this would be rendered as 3 lines,
3rd line empty (but taking space, and numbered 3).

Another testcase, with non-Pascal formatting:
https://castle-engine.io/wp/2025/05/24/web-target-progress-editor-on-web-proof-of-concept-openurl-right-mouse-button-many-new-demos-creature-ai-3d-model-viewer-physics-shooting-auto-tests-kraft-and-vampyre-imaging-on-web-wa/

Note: No need to strip initial <code...>, let plugin do it by
"Remove <code> tags surrounding the shortcode content" setting on
https://castle-engine.io/wp/wp-admin/options-general.php?page=urvanov_syntax_highlighter_settings

//$content = preg_replace('/^<code>/i', '', $content);
//$content = preg_replace('/^<code class="language-[a-zA-Z0-9_]+">/i', '', $content);

We only strip ending newline + </code> better.

We must hook 'the_posts' (not 'the_content') because Urvanov captures <pre>
blocks during its 'the_posts' filter at priority 100: each <pre>...</pre> is
replaced with a [crayon-UID/] placeholder and the inner code is stashed in
the plugin's queue. By the time 'the_content' fires, there is no <pre> left
to clean. Running on 'the_posts' at priority 99 lets us pre-clean each
post's content before Urvanov's phase-1 capture sees it.
*/
function cge_strip_trailing_newline_in_pre($content) {
    if (strpos($content, '</code>') === false) {
        return $content;
    }
    return preg_replace_callback(
        '#<pre\b[^>]*>.*?</pre>#is',
        function ($m) {
            return preg_replace('|\n</code>|i', '', $m[0]);
        },
        $content
    );

    // for debugging:
    //return $content . '<pre>what does the_content 99 hook see?' . htmlspecialchars($content) . '</pre>';
}
add_filter('the_posts', function ($posts) {
    if (!is_array($posts)) {
        return $posts;
    }
    foreach ($posts as $post) {
        if (!empty($post->post_content)) {
            $post->post_content = cge_strip_trailing_newline_in_pre($post->post_content);
        }
    }
    return $posts;
}, 99);

/**
 * Automatically add any tags you may have added to your post
 * to the end of each message shared by Jetpack Social
 * on your connected Social Networks.
 *
 * @see https://herve.bzh/jetpack-hashtags-posts-shared-mastodon/
 */

/**
 * Append a post's tags to saved Jetpack Social Meta data.
 *
 * @param int     $post_id Post ID.
 * @param WP_Post $post    Post object.
 *
 * @return void
 */
function cge_jetpack_social_metadata_hashtags($post_id, $post)
{
	// Grab the tags of the post.
	$post_tags = get_the_tags( $post_id );

	// Append tags to custom message.
	if ( ! empty( $post_tags ) ) {
		/*
		 * Let's build an array of tags.
		 * We'll massage the output a bit to add hashtags in front of each tag.
         *
         * Note: We do not capitalize the first letter of each word,
         * we assume tags are already in CamelCase.
         * This matches Mastodon CamelCase conventions and makes our
         * tags like GameDev, WebGL, glTF all look correct.
		 */
		$post_tags_array = array_map(
			function ( $tag ) {
				// Camel case the tag name and remove spaces as well as apostrophes.
				$tag = preg_replace( '/\s+|\'|-/', '', $tag->name );

				// Return with a '#' prepended.
				return '#' . $tag;
			},
			$post_tags
		);

		// Build a string of the tags. Separate by just space, as common on Mastodon.
		$hash_tags = implode( ' ', $post_tags_array );

		/*
		 * Get the existing custom message if it exists.
		 * If not, our custom message will be the post title.
		 */
		$custom_message = get_post_meta( $post_id, '_wpas_mess', true );
		if ( empty( $custom_message ) ) {
			$custom_message = get_the_title( $post );
		}

		// Append our generated hashtags to the custom message.
		$custom_message .= ' ' . sanitize_text_field( $hash_tags );

		// Update post meta with the new message.
		update_post_meta( $post_id, '_wpas_mess', $custom_message );
	}
}
add_action('publish_post', 'cge_jetpack_social_metadata_hashtags', 10, 2);
