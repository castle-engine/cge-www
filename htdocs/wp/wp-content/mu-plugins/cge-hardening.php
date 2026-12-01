<?php
/**
 * Plugin Name: CGE hardening
 * Description: Limit XML-RPC to pingbacks only.
 *
 * This is a "must-use" plugin: WordPress loads every PHP file in
 * wp-content/mu-plugins/ automatically, it cannot be disabled from the admin panel.
 *
 * XML-RPC (xmlrpc.php) by default exposes ~80 methods, including wp.getUsersBlogs
 * and other methods that accept username + password. Combined with system.multicall,
 * a bot can test hundreds of passwords in a single HTTP request, bypassing
 * per-request login limits.
 *
 * We only need XML-RPC to receive pingbacks, so we keep only the pingback methods.
 * system.multicall, system.listMethods and system.getCapabilities are added later
 * by IXR_Server itself (not filterable), but multicall can then only call
 * the remaining pingback methods, so it's harmless.
 */

if (!defined('ABSPATH')) {
	exit;
}

add_filter('xmlrpc_methods', function ($methods) {
	return array_intersect_key($methods, array_flip([
		'pingback.ping',
		'pingback.extensions.getPingbacks',
	]));
});
