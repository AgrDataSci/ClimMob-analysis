# ................................................................
# Plackett-Luce analysis of the ranking traits
#
# Each output (log-worth plots, worth map, ANOVA, net winning,
# reliability, Kendall tau) has its own function and runs as its own
# pipeline step, so a failure in one does not remove the others from
# the report. assemble_PL_models() puts them back together in the
# PL_models list used by the report template.
# ................................................................

#' Rankings for every trait kept in rank_dat
#'
#' Rankings with a poorly connected network get pseudo rankings so
#' the model can be fitted.
build_trait_rankings = function(cmdata, rank_dat) {

  R = lapply(rank_dat$trait_list, function(x) {
    rank_tricot(cmdata[, c(rank_dat$technologies_index, x$strings)],
                items = rank_dat$technologies_index,
                input = x$strings,
                validate.rankings = TRUE)
  })

  poorly_connected = vapply(R, function(x) {
    connectivity(x, verbose = FALSE)$no > 1
  }, logical(1))

  R[poorly_connected] = lapply(R[poorly_connected], force_pseudo_rank)

  R

}

#' Fit one Plackett-Luce model per trait
fit_trait_models = function(R) {
  lapply(R, PlackettLuce)
}

#' Log-worth plot for each trait, centred on the reference item(s)
make_logworth_plots = function(mod, rank_dat) {

  plots = list()

  for (m in seq_along(mod)) {

    p = tryCatch(
      plot_logworth(mod[[m]], ref = rank_dat$reference_tech, ci.level = 0.5) +
        labs(title = paste0(rank_dat$trait_names[m], " (n = ", length(mod[[m]]$rankings), ")")),
      error = function(e) {
        message("Log-worth plot failed for '", rank_dat$trait_names[m], "': ", conditionMessage(e))
        NULL
      })

    plots[m] = list(p)

  }

  overall = plots[[rank_dat$reference_trait_index]]

  list(logworth_overall = overall,
       logworth_plot = Filter(Negate(is.null), plots))

}

#' Worth map, the performance of every item in every trait
make_worthmap = function(mod, rank_dat) {

  worth_map(mod, labels = rank_dat$trait_names, labels.order = rev(rank_dat$trait_names)) +
    labs(x = "", y = "") +
    theme(axis.text = element_text(color = "grey20"),
          strip.text.x = element_text(color = "grey20"),
          axis.text.x = element_text(size = 10, angle = 45, vjust = 1, hjust = 1, color = "grey20"),
          axis.text.y = element_text(size = 10, angle = 0, vjust = 1, hjust = 1, color = "grey20"))

}

#' ANOVA table, one line per trait
make_anova_table = function(mod, rank_dat) {

  aov_tbl = lapply(seq_along(mod), function(i) {
    tr = rank_dat$trait_list[[i]]
    a = pl_anova(mod[[i]])[-1, ]
    a[1, "Model"] = paste0(tr$name, " [", tr$assessment, "]")
    a
  })

  aov_tbl = do.call("rbind", aov_tbl)
  rownames(aov_tbl) = seq_len(nrow(aov_tbl))
  names(aov_tbl)[names(aov_tbl) == "Model"] = "Trait"

  aov_tbl

}

#' Favourability of every item in every trait (issue #117)
#'
#' From gosset::preference_index(), the probability (in %) that an item is
#' ranked first (top) or last (bottom) in the sets where it was tested,
#' and their difference, the net winning or favourability score.
make_netwinning_table = function(R, rank_dat) {

  nw = lapply(seq_along(R), function(i) {
    x = preference_index(R[[i]])
    x = x[, c("item", "n", "top", "bottom", "net_winning")]
    x$trait = rank_dat$trait_names[i]
    x
  })

  nw = do.call("rbind", nw)
  nw = nw[c("trait", "item", "n", "top", "bottom", "net_winning")]
  nw[4:6] = lapply(nw[4:6], function(x) round(x, 1))
  rownames(nw) = NULL

  nw

}

#' Reliability, the probability of outperforming each check
#'
#' The data for all checks is returned (previous versions kept only
#' the last check), with a column "check". The plot follows the layout
#' of the gosset vignette on gari and eba consumer testing: one point
#' per item with the probability of being preferred over the check,
#' bars of one quasi standard error and a line at 0.5, where the item
#' and the check are equally likely to win. Items are sorted by their
#' reliability in the reference trait, and each trait has its own panel.
#'
#' @examples
#' \dontrun{
#' rel = make_reliability(res$models, res$rank_dat)
#' rel$reliability_plot[[1]]
#' }
make_reliability = function(mod, rank_dat) {

  trait_names = rank_dat$trait_names
  ref_trait = trait_names[rank_dat$reference_trait_index %||% length(trait_names)]
  reliability_data = data.frame()
  reliability_plot = list()

  for (check in rank_dat$reference_tech) {

    rel = do.call("rbind", lapply(seq_along(mod), function(i) {
      r = reliability(mod[[i]], ref = check)
      r$trait = trait_names[i]
      r
    }))

    rel = rel[!rel$item %in% check, ]
    rel$improvement = round(rel$reliability / 0.5 - 1, 2)
    rel$check = check

    # reference trait first, items sorted by their reliability in it
    trait_levels = c(ref_trait, setdiff(trait_names, ref_trait))
    rel$trait = factor(rel$trait, levels = trait_levels)
    ord = rel[rel$trait == ref_trait, ]
    item_levels = unique(c(as.character(ord$item[order(ord$reliability)]),
                           as.character(rel$item)))
    rel$item = factor(rel$item, levels = item_levels)
    rel = rel[order(rel$trait, rel$item), ]
    rownames(rel) = NULL

    reliability_data = rbind(reliability_data, rel)

    # bars of one quasi standard error, kept between 0 and 1
    pdat = rel
    se = pdat$reliabilitySE
    se[is.na(se)] = 0
    pdat$lower = pmax(pdat$reliability - se, 0)
    pdat$upper = pmin(pdat$reliability + se, 1)

    reliability_plot[[length(reliability_plot) + 1]] =
      ggplot(data = pdat, aes(x = reliability, y = item)) +
      geom_vline(xintercept = 0.5, colour = "grey40", linewidth = 0.8) +
      geom_errorbar(aes(xmin = lower, xmax = upper),
                    width = 0.2, colour = "grey40", orientation = "y") +
      geom_point(size = 2.5, colour = pal_one("dark")) +
      facet_wrap(~ trait, labeller = label_wrap_gen(width = 25)) +
      scale_x_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1), labels = c("0", "0.5", "1")) +
      theme_bw() +
      theme(panel.grid.minor = element_blank(),
            strip.background = element_blank(),
            strip.text = element_text(face = "bold", size = 9)) +
      labs(x = tr("lab_prob_outperform", check = check), y = "")

  }

  list(reliability_plot = reliability_plot,
       reliability_data = reliability_data)

}

#' Bootstrap interval of Kendall tau between two traits
#'
#' Participants are resampled with replacement, which keeps the
#' dependence between the traits ranked by the same person.
#'
#' @param r1,r2 rankings of the same participants for two traits
#' @param nboot number of bootstrap resamples
#' @param level coverage of the interval
#' @param seed random seed
#' @return a numeric vector with the lower and upper limits
#' @examples
#' # kendall_boot_interval(r_overall, r_yield, nboot = 200)
kendall_boot_interval = function(r1, r2, nboot = 200, level = 0.95, seed = 1L) {

  n = nrow(unclass(r1))

  taus = with_seed(seed, vapply(seq_len(nboot), function(b) {
    i = sample.int(n, n, replace = TRUE)
    tryCatch(kendallTau(r1[i, ], r2[i, ], na.omit = FALSE)$kendallTau[1],
             error = function(e) NA_real_)
  }, numeric(1)))

  a = (1 - level) / 2
  unname(stats::quantile(taus, c(a, 1 - a), na.rm = TRUE))

}

#' Kendall tau between the reference trait and the other traits
#'
#' @param nboot bootstrap resamples of participants for the 95%
#'  intervals, 0 to skip them
make_kendall = function(cmdata, rank_dat, nboot = 200) {

  trait_list = rank_dat$trait_list
  ref_i = rank_dat$reference_trait_index
  items = rank_dat$technologies_index

  if (length(trait_list) < 2) {
    return(list(kendall = data.frame(),
                strongest_link = "",
                weakest_link = "",
                kendall_plot = NULL))
  }

  rank_of = function(strings) {
    rank_tricot(cmdata[, c(items, strings)], items = items,
                input = strings, validate.rankings = TRUE)
  }

  r1 = rank_of(trait_list[[ref_i]]$strings)

  others = trait_list[-ref_i]

  kendall = do.call("rbind", lapply(others, function(x) {
    r2 = rank_of(x$strings)
    k = kendallTau(r1, r2, na.omit = FALSE)
    ci = if (nboot > 0) kendall_boot_interval(r1, r2, nboot = nboot) else c(NA_real_, NA_real_)
    k$lower = ci[1]
    k$upper = ci[2]
    k
  }))

  kendall$trait = vapply(others, function(x) paste0(x$name, " [", x$assessment, "]"),
                         character(1), USE.NAMES = FALSE)

  kendall = kendall[order(kendall$kendallTau, decreasing = TRUE), ]

  strongest_link = c(kendall$trait[1], round(kendall$kendallTau[1], 2))
  weakest_link = c(kendall$trait[nrow(kendall)], round(kendall$kendallTau[nrow(kendall)], 2))

  kendall = kendall[, c("trait", "kendallTau", "lower", "upper", "Zvalue", "Pr(>|z|)")]
  kendall$kendallTau = round(kendall$kendallTau, 3)
  kendall$lower = round(kendall$lower, 3)
  kendall$upper = round(kendall$upper, 3)
  kendall$Zvalue = round(kendall$Zvalue, 3)
  stars = stars.pval(kendall[, "Pr(>|z|)"])
  kendall[, "Pr(>|z|)"] = paste(format(kendall[, "Pr(>|z|)"], scientific = TRUE, digits = 3), stars)
  kendall$trait = factor(kendall$trait, levels = rev(kendall$trait))

  kendall_plot = ggplot(data = kendall, aes(y = kendallTau, x = trait, fill = trait)) +
    geom_col(show.legend = FALSE, width = 0.7) +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.25,
                  colour = "grey25", na.rm = TRUE) +
    geom_hline(yintercept = 0, colour = "grey40") +
    coord_flip() +
    scale_fill_manual(values = pal_sequential(nrow(kendall))) +
    theme_classic() +
    theme(legend.position = "bottom",
          legend.text = element_text(size = 12, color = "grey20"),
          axis.text.y = element_text(size = 12, color = "grey20"),
          axis.title = element_text(size = 12, color = "grey20"),
          axis.text.x = element_text(size = 12, vjust = 1, hjust = 1, color = "grey20")) +
    labs(x = tr("col_trait"), y = tr("col_kendall"))

  names(kendall) = c("Trait", "Kendall tau", "Lower 95%", "Upper 95%", "Z value", "Pr(>|z|)")
  row.names(kendall) = seq_len(nrow(kendall))

  list(kendall = kendall,
       strongest_link = strongest_link,
       weakest_link = weakest_link,
       kendall_plot = kendall_plot,
       nboot = nboot)

}

#' Put the parts back together in the list used by the report
assemble_PL_models = function(mod, logworth, worthmap, anova_tbl,
                              netwinning, reliability, kendall) {

  list(PL_models = mod,
       logworth_overall = logworth$logworth_overall,
       netwinning = netwinning,
       worthmap = worthmap,
       ANOVA = anova_tbl,
       logworth_plot = logworth$logworth_plot,
       kendall = kendall,
       reliability_plot = reliability$reliability_plot,
       reliability_data = reliability$reliability_data)

}

# Placeholders used when a part could not be produced
error_data_logworth = list(logworth_overall = NULL, logworth_plot = list())
error_data_reliability = list(reliability_plot = list(), reliability_data = data.frame())
error_data_kendall = list(kendall = data.frame(), strongest_link = "",
                          weakest_link = "", kendall_plot = NULL, nboot = 0)
